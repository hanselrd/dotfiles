package shelltest

import (
	"context"
	"fmt"
	"io"
	"os/exec"
	"slices"
	"strings"
	"sync"
	"testing"

	"github.com/samber/lo"
	"mvdan.cc/sh/v3/syntax"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/internal/marker"
	"github.com/hanselrd/dotfiles/internal/shell/internal/process"
)

type Fake struct {
	tb       testing.TB
	mu       sync.Mutex
	handlers map[string]Handler
	missing  map[string]bool
	calls    []Call
	messages []string
	logs     []string
}

var _ process.Runner = (*Fake)(nil)

func (f *Fake) Answer(name string, handler Handler) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.handlers[name] = handler
}

// Uninstall makes LookPath report the programs as missing. The fake treats all other
// programs as installed.
func (f *Fake) Uninstall(names ...string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	for _, name := range names {
		f.missing[name] = true
	}
}

func (f *Fake) Calls(name string) []Call {
	f.mu.Lock()
	defer f.mu.Unlock()
	return lo.Filter(f.calls, func(call Call, _ int) bool { return call.Argv[0] == name })
}

func (f *Fake) Commands() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	return lo.Map(f.calls, func(call Call, _ int) string { return commandLine(call.Argv) })
}

// Skipped returns what --dry-run announced and did not do: command lines without their shell
// marker, and descriptions that the code gave to Shell.ShouldProceed.
func (f *Fake) Skipped() []string {
	return lo.FilterMap(f.Messages(), func(message string, _ int) (string, bool) {
		rest, isSkipped := strings.CutPrefix(message, marker.DryRun)
		if after, isSh := strings.CutPrefix(rest, marker.Command); isSh {
			return after, isSkipped
		}
		after, _ := strings.CutPrefix(rest, marker.BashCommand)
		return after, isSkipped
	})
}

// Messages returns the message of each log record that the logger enabled. The logger of
// shelltest.New enables every level.
func (f *Fake) Messages() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	return slices.Clone(f.messages)
}

// Logs returns every log record as its message followed by its attributes. Use it to check
// that a text is nowhere in the log.
func (f *Fake) Logs() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	return slices.Clone(f.logs)
}

func (f *Fake) LookPath(name string) (string, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.missing[name] {
		return "", &exec.Error{Name: name, Err: exec.ErrNotFound}
	}
	return "/fake/bin/" + name, nil
}

func (f *Fake) Run(ctx context.Context, spec process.Spec) process.Exit {
	// Like exec, never start a process after cancellation.
	if err := ctx.Err(); err != nil {
		return process.Exit{Err: err}
	}
	stdin, err := readInput(spec.Stdin)
	if err != nil {
		f.tb.Errorf("shelltest: reading the input of %v: %v", spec.Argv, err)
	}
	return f.callHandler(spec, stdin, spec.Stdout)
}

func (f *Fake) RunPipeline(
	ctx context.Context,
	specs []process.Spec,
	onProgress func(bytes int),
) ([]process.Exit, error) {
	if err := ctx.Err(); err != nil {
		return nil, err
	}
	exits := make([]process.Exit, len(specs))
	stdin, err := readInput(specs[0].Stdin)
	if err != nil {
		return nil, fmt.Errorf("reading the input of the pipeline: %w", err)
	}
	for i, spec := range specs {
		var out strings.Builder
		var stdout io.Writer = &out
		if i == len(specs)-1 {
			stdout = spec.Stdout
		}
		exits[i] = f.callHandler(spec, stdin, stdout)
		stdin = out.String()
		if i == 0 && onProgress != nil && stdin != "" {
			onProgress(len(stdin))
		}
	}
	return exits, nil
}

func (f *Fake) callHandler(spec process.Spec, stdin string, stdout io.Writer) process.Exit {
	call := Call{
		Argv:  slices.Clone(spec.Argv),
		Dir:   spec.Dir,
		Env:   slices.Clone(spec.Env),
		Stdin: stdin,

		IsInteractive: spec.IsInteractive,
	}
	f.mu.Lock()
	f.calls = append(f.calls, call)
	handler, ok := f.handlers[call.Argv[0]]
	isMissing := f.missing[call.Argv[0]]
	f.mu.Unlock()
	if isMissing {
		return process.Exit{Err: &exec.Error{Name: call.Argv[0], Err: exec.ErrNotFound}}
	}
	if !ok {
		f.tb.Errorf("shelltest: no handler for %q (register one with Fake.Answer)", call.Argv[0])
		return process.Exit{Code: shell.ExitNotFound}
	}

	reply := handler(call)
	writeText(stdout, reply.Stdout)
	writeText(spec.Stderr, reply.Stderr)
	return process.Exit{Code: reply.ExitCode, Signal: reply.Signal, Err: reply.Err}
}

func writeText(out io.Writer, text string) {
	if out != nil && text != "" {
		// A failed write has no effect on the test.
		_, _ = io.WriteString(out, text)
	}
}

func readInput(stdin io.Reader) (string, error) {
	if stdin == nil {
		return "", nil
	}
	data, err := io.ReadAll(stdin)
	return string(data), err
}

func commandLine(argv []string) string {
	return strings.Join(lo.Map(argv, func(word string, _ int) string {
		if quoted, err := syntax.Quote(word, syntax.LangBash); err == nil {
			return quoted
		}
		return word
	}), " ")
}
