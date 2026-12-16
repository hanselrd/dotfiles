package shell

import (
	"context"
	"errors"
	"fmt"
	"log/slog"
	"os/exec"
	"slices"
	"strconv"
	"strings"

	"github.com/hanselrd/dotfiles/internal/logging"
	"github.com/hanselrd/dotfiles/internal/shell/internal/marker"
	"github.com/hanselrd/dotfiles/internal/shell/internal/process"
)

type Command struct {
	sh   *Shell
	argv []string

	dir string
	env []string
	// nil means no input. An empty string is a different value.
	input           *string
	loggedInputPath string

	allowedExitCodes  []int
	isAnyExitCodeOK   bool
	isQuiet           bool
	isSensitive       bool
	isInteractive     bool
	survivesInterrupt bool
}

var _ fmt.Stringer = (*Command)(nil)

func (c *Command) Dir(dir string) *Command { c.dir = dir; return c }

// Env adds these KEY=VALUE entries to the environment of the caller.
func (c *Command) Env(entries ...string) *Command { c.env = append(c.env, entries...); return c }

func (c *Command) Input(text string) *Command { c.input = &text; return c }

// InputFrom sends text as the input. The file at path must hold text. The logged command line
// then reads the input from path, so that a user can run the line.
func (c *Command) InputFrom(path, text string) *Command {
	c.input, c.loggedInputPath = &text, path
	return c
}

func (c *Command) AllowExitCodes(codes ...int) *Command {
	c.allowedExitCodes = slices.Clone(codes)
	return c
}

func (c *Command) AllowAnyExitCode() *Command { c.isAnyExitCodeOK = true; return c }

// Quiet announces the command at debug level, not at info level.
func (c *Command) Quiet() *Command { c.isQuiet = true; return c }

// Sensitive keeps the input and the stdout out of the log. The command still returns them.
func (c *Command) Sensitive() *Command { c.isSensitive = true; return c }

// Interactive lets the command read the terminal of the caller, for example when sudo asks
// for a password. Without it, a command reads only the text of Input.
func (c *Command) Interactive() *Command { c.isInteractive = true; return c }

// SurviveInterrupt exists for pagers, which use Ctrl-C themselves.
func (c *Command) SurviveInterrupt() *Command { c.survivesInterrupt = true; return c }

func (c *Command) Run(ctx context.Context) error {
	level := announceLevel(c.isQuiet)
	mark, line := c.announcement()
	if c.sh.isDryRun {
		c.sh.announceSkipped(ctx, level, mark, line)
		return nil
	}
	c.sh.announce(ctx, level, mark, line)
	c.logInput(ctx)

	spec := c.spec()
	spec.Stdout, spec.Stderr = c.sh.stdout, c.sh.stderr
	runCtx := ctx
	if c.survivesInterrupt {
		runCtx = context.WithoutCancel(ctx)
	}
	exit := c.sh.runner.Run(runCtx, spec)
	c.logExit(ctx, exit)
	return c.check(exit, "")
}

// Read removes the trailing newlines of stdout. A failure carries the stderr in its error.
func (c *Command) Read(ctx context.Context) (string, error) {
	stdout, stderr, exit := c.runCaptured(ctx)
	if err := c.check(exit, stderr); err != nil {
		return "", err
	}
	return strings.TrimRight(stdout, "\n"), nil
}

type Result struct {
	ExitCode int
	Stdout   string
	Stderr   string
}

func (c *Command) ReadResult(ctx context.Context) (Result, error) {
	stdout, stderr, exit := c.runCaptured(ctx)
	if err := c.check(exit, stderr); err != nil {
		return Result{}, err
	}
	return Result{ExitCode: exit.Code, Stdout: stdout, Stderr: stderr}, nil
}

func announceLevel(isQuiet bool) slog.Level {
	if isQuiet {
		return slog.LevelDebug
	}
	return slog.LevelInfo
}

func (c *Command) spec() process.Spec {
	spec := process.Spec{Argv: c.argv, Dir: c.dir, Env: c.env, IsInteractive: c.isInteractive}
	if c.input != nil {
		spec.Stdin = strings.NewReader(*c.input)
	}
	return spec
}

func (c *Command) logInput(ctx context.Context) {
	if c.input != nil && !c.isSensitive {
		c.sh.logInput(ctx, *c.input)
	}
}

func (c *Command) logExit(ctx context.Context, exit process.Exit) {
	if exit.Err == nil {
		c.sh.logger.DebugContext(ctx, "exit status "+strconv.Itoa(exit.Code))
	}
}

func (c *Command) runCaptured(ctx context.Context) (stdout, stderr string, exit process.Exit) {
	mark, line := c.announcement()
	c.sh.announce(ctx, announceLevel(c.isQuiet), mark, line)
	c.logInput(ctx)

	var out, errOut strings.Builder
	var outLines *lineWriter
	if !c.isSensitive {
		outLines = c.sh.newLineLogger(ctx, logging.LevelTrace, marker.Stdout)
	}
	errLines := c.sh.newLineLogger(ctx, slog.LevelDebug, marker.Stderr)
	spec := c.spec()
	spec.Stdout, spec.Stderr = copyLines(&out, outLines), copyLines(&errOut, errLines)
	exit = c.sh.runner.Run(ctx, spec)
	outLines.flush()
	errLines.flush()
	c.logExit(ctx, exit)
	return out.String(), errOut.String(), exit
}

func (c *Command) check(exit process.Exit, stderr string) error {
	if exit.Err != nil {
		return c.startError(exit.Err)
	}
	if c.isAnyExitCodeOK || slices.Contains(c.allowedExitCodes, exit.Code) {
		return nil
	}
	return &CommandError{Argv: c.argv, ExitCode: exit.Code, Signal: exit.Signal, Stderr: stderr}
}

func (c *Command) startError(err error) error {
	if errors.Is(err, exec.ErrNotFound) {
		return fmt.Errorf("command not found: %s: %w", c.argv[0], exec.ErrNotFound)
	}
	return fmt.Errorf("running %s: %w", c.argv[0], err)
}
