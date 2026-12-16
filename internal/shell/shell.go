// Package shell runs external programs from argument lists, never from shell strings.
//
// Three verbs run a Command:
//
//	Run         obeys --dry-run, and the output goes to the Shell output
//	Read        always runs, and returns stdout as trimmed text
//	ReadResult  always runs, and returns the exit status and the output
//
// The log shows each stream line by line behind a marker: "< " for stdin, "> " for stdout
// and "! " for stderr. -v shows stderr and the exit status. -vv also shows stdin and stdout.
// Sensitive hides stdin and stdout at every level.
package shell

import (
	"context"
	"io"
	"log/slog"
	"os"
	"slices"

	"github.com/samber/lo"
	"golang.org/x/term"

	"github.com/hanselrd/dotfiles/internal/logging"
	"github.com/hanselrd/dotfiles/internal/shell/internal/marker"
	"github.com/hanselrd/dotfiles/internal/shell/internal/process"
)

const (
	ExitSuccess   = 0
	ExitFailure   = 1
	ExitUsage     = 2
	ExitNotFound  = 127
	ExitInterrupt = 130

	ExitSignalBase = process.SignalExitBase
)

type Shell struct {
	logger           *slog.Logger
	stdout           io.Writer
	stderr           io.Writer
	isDryRun         bool
	isUnattended     bool
	runner           process.Runner
	isTerminalForced bool
}

type Option func(*Shell)

func WithRunner(runner process.Runner) Option {
	return func(s *Shell) { s.runner = runner }
}

// WithOutput sets where Run sends the output of commands. Read and ReadResult capture it.
func WithOutput(stdout, stderr io.Writer) Option {
	return func(s *Shell) { s.stdout, s.stderr = stdout, stderr }
}

func WithDryRun() Option {
	return func(s *Shell) { s.isDryRun = true }
}

func WithLogHandler(wrap func(slog.Handler) slog.Handler) Option {
	return func(s *Shell) { s.logger = slog.New(wrap(s.logger.Handler())) }
}

func WithTerminalOutput() Option {
	return func(s *Shell) { s.isTerminalForced = true }
}

func WithUnattended() Option {
	return func(s *Shell) { s.isUnattended = true }
}

func New(logger *slog.Logger, options ...Option) *Shell {
	s := &Shell{logger: logger, stdout: os.Stdout, stderr: os.Stderr, runner: process.OS{}}
	for _, option := range options {
		option(s)
	}
	return s
}

// Logger returns the logger of the commands, so that app messages obey the same verbosity flags.
func (s *Shell) Logger() *slog.Logger { return s.logger }

func (s *Shell) Stdout() io.Writer { return s.stdout }

// IsOutputTerminal is false when the output goes to a file or to a pipe. Code that prints a
// secret asks it first, so that a redirect does not keep the secret.
func (s *Shell) IsOutputTerminal() bool {
	file, ok := s.stdout.(*os.File)
	return s.isTerminalForced || ok && term.IsTerminal(int(file.Fd()))
}

// IsDryRun is for code that must plan differently in a dry run. Code that changes things
// without a command calls ShouldProceed instead.
func (s *Shell) IsDryRun() bool { return s.isDryRun }

func (s *Shell) IsUnattended() bool { return s.isUnattended }

func (s *Shell) Command(name string, args ...string) *Command {
	return &Command{
		sh:               s,
		argv:             slices.Concat([]string{name}, args),
		allowedExitCodes: []int{ExitSuccess},
	}
}

// RequirePrograms lists all missing programs in its error, and errors.Is(err, exec.ErrNotFound)
// is true for it. It also checks during --dry-run, because the real run would fail the same way.
func (s *Shell) RequirePrograms(names ...string) error {
	missing := lo.Filter(names, func(name string, _ int) bool {
		_, err := s.runner.LookPath(name)
		return err != nil
	})
	if len(missing) > 0 {
		return &missingProgramsError{names: missing}
	}
	return nil
}

// ShouldProceed announces a side effect that Go code does without a command. It returns false
// under --dry-run, and the caller then skips the side effect.
//
// The attributes go on the log line. Give "command" the line that does the same in a shell,
// so that a user can run it.
func (s *Shell) ShouldProceed(ctx context.Context, description string, attrs ...any) bool {
	if s.isDryRun {
		s.logger.InfoContext(ctx, marker.DryRun+description, attrs...)
		return false
	}
	s.logger.DebugContext(ctx, description, attrs...)
	return true
}

func (s *Shell) announce(ctx context.Context, level slog.Level, mark, line string) {
	s.logger.Log(ctx, level, mark+line)
}

func (s *Shell) announceSkipped(ctx context.Context, level slog.Level, mark, line string) {
	s.logger.Log(ctx, level, marker.DryRun+mark+line)
}

func (s *Shell) newLineLogger(ctx context.Context, level slog.Level, mark string) *lineWriter {
	if !s.logger.Enabled(ctx, level) {
		return nil
	}
	return &lineWriter{emit: func(line string) { s.logger.Log(ctx, level, mark+line) }}
}

func (s *Shell) logInput(ctx context.Context, text string) {
	lines := s.newLineLogger(ctx, logging.LevelTrace, marker.Stdin)
	if lines == nil {
		return
	}
	// A lineWriter never fails.
	_, _ = lines.Write([]byte(text))
	lines.flush()
}
