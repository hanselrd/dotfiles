package cli_test

import (
	"context"
	"errors"
	"fmt"
	"log/slog"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/cli/clitest"
	"github.com/hanselrd/dotfiles/internal/logging"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func run(t *testing.T, app *cli.App, args ...string) int {
	t.Helper()
	_, fake := shelltest.New(t)
	status, _, _ := clitest.Run(t, app, fake, args...)
	return status
}

type seen struct {
	ran      bool
	args     []string
	isDryRun bool
	isDebug  bool
	isTrace  bool

	isUnattended bool
}

func record(into *seen) func(context.Context, *shell.Shell, []string) error {
	return func(ctx context.Context, sh *shell.Shell, args []string) error {
		*into = seen{
			ran:      true,
			args:     args,
			isDryRun: sh.IsDryRun(),
			isDebug:  sh.Logger().Enabled(ctx, slog.LevelDebug),
			isTrace:  sh.Logger().Enabled(ctx, logging.LevelTrace),

			isUnattended: sh.IsUnattended(),
		}
		return nil
	}
}

func TestApp_YesNeedsAQuestion(t *testing.T) {
	var got seen
	app := cli.New("demo", "Demo.")
	app.SetAction(cli.AnyArgs(record(&got)))

	if status := run(t, app, "-y"); status != shell.ExitUsage || got.ran {
		t.Errorf("exit status %d, ran %t, want %d and false", status, got.ran, shell.ExitUsage)
	}
}

func TestApp_GlobalFlags(t *testing.T) {
	t.Setenv("LOG_LEVEL", "")
	tests := []struct {
		name string
		args []string
		want seen
	}{
		{"defaults", nil, seen{}},
		{"dry run", []string{"-n"}, seen{isDryRun: true}},
		{"-v turns debug on", []string{"-v"}, seen{isDebug: true}},
		{"-vv turns trace on", []string{"-vv"}, seen{isDebug: true, isTrace: true}},
		{"long flags", []string{"--dry-run", "--verbose"}, seen{isDryRun: true, isDebug: true}},
		{"-q wins over -v", []string{"-q", "-v"}, seen{}},
		{"-y skips confirmation", []string{"-y"}, seen{isUnattended: true}},
		{"--yes skips confirmation", []string{"--yes"}, seen{isUnattended: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var got seen
			app := cli.New("demo", "Demo.")
			app.SetAction(cli.AnyArgs(record(&got)).AsksQuestions())

			if status := run(t, app, tt.args...); status != shell.ExitSuccess {
				t.Fatalf("exit status %d, want %d", status, shell.ExitSuccess)
			}
			if got.isDryRun != tt.want.isDryRun || got.isDebug != tt.want.isDebug ||
				got.isTrace != tt.want.isTrace ||
				got.isUnattended != tt.want.isUnattended {
				t.Errorf("got %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestApp_GlobalFlagsPosition(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		args []string
	}{
		{"before", []string{"-n", "sub", "x"}},
		{"after the arguments", []string{"sub", "x", "-n"}},
		{"between", []string{"sub", "-n", "x"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			var got seen
			app := cli.New("demo", "Demo.")
			app.AddCommand("sub", "Takes arguments.", cli.AnyArgs(record(&got)))

			if status := run(t, app, tt.args...); status != shell.ExitSuccess {
				t.Fatalf("exit status %d", status)
			}
			if !got.isDryRun || len(got.args) != 1 || got.args[0] != "x" {
				t.Errorf("got %+v, want dry run with args [x]", got)
			}
		})
	}
}

func TestApp_RunExitStatus(t *testing.T) {
	t.Parallel()
	failing := cli.NoArgs(
		func(context.Context, *shell.Shell) error { return errors.New("it broke") },
	)
	tests := []struct {
		name string
		args []string
		want int
	}{
		{"success", []string{"ok"}, shell.ExitSuccess},
		{"runtime failure", []string{"fail"}, shell.ExitFailure},
		{"unknown flag", []string{"ok", "--nope"}, shell.ExitUsage},
		{"unknown command", []string{"nope"}, shell.ExitUsage},
		{"a failing run after good arguments", []string{"-n", "fail"}, shell.ExitFailure},
		{"help", []string{"--help"}, shell.ExitSuccess},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			app := cli.New("demo", "Demo.")
			app.AddCommand("ok", "Works.", cli.AnyArgs(record(&seen{})))
			app.AddCommand("fail", "Breaks.", failing)

			if got := run(t, app, tt.args...); got != tt.want {
				t.Errorf("exit status %d, want %d", got, tt.want)
			}
		})
	}
}

func TestApp_RunInterrupt(t *testing.T) {
	t.Parallel()
	app := cli.New("demo", "Demo.")
	app.SetAction(cli.NoArgs(func(ctx context.Context, _ *shell.Shell) error {
		return context.Canceled
	}))
	_, fake := shelltest.New(t)

	status, _, stderr := clitest.Run(t, app, fake)

	if status != shell.ExitInterrupt {
		t.Errorf("exit status %d, want %d", status, shell.ExitInterrupt)
	}
	if strings.Contains(stderr, "ERR") {
		t.Errorf("an interrupt is not an error, but stderr is:\n%s", stderr)
	}
}

func TestApp_RunDeclined(t *testing.T) {
	t.Parallel()
	app := cli.New("demo", "Demo.")
	app.SetAction(cli.NoArgs(func(context.Context, *shell.Shell) error {
		return fmt.Errorf("asking: %w", cli.ErrDeclined)
	}))
	_, fake := shelltest.New(t)

	status, _, stderr := clitest.Run(t, app, fake)

	if status != shell.ExitFailure {
		t.Errorf(
			"exit status %d, want %d, so that a script can see the answer",
			status,
			shell.ExitFailure,
		)
	}
	if !strings.Contains(stderr, "WRN") || !strings.Contains(stderr, "canceled, nothing changed") ||
		strings.Contains(stderr, "ERR") {
		t.Errorf("a No is a warning, and not an error, but stderr is:\n%s", stderr)
	}
}

func TestApp_RunTwice(t *testing.T) {
	t.Parallel()
	var got seen
	app := cli.New("demo", "Demo.")
	app.AddCommand("ok", "Works.", cli.AnyArgs(record(&got)))

	if status := run(t, app, "-n", "ok"); status != shell.ExitSuccess || !got.isDryRun {
		t.Fatalf("first run: exit status %d, dry run %t", status, got.isDryRun)
	}
	if status := run(t, app, "ok"); status != shell.ExitSuccess || got.isDryRun {
		t.Errorf("second run: exit status %d, dry run %t, want no dry run", status, got.isDryRun)
	}
	if status := run(t, app, "--nope"); status != shell.ExitUsage {
		t.Errorf("third run: exit status %d, want %d", status, shell.ExitUsage)
	}
}

func TestApp_SetEnv(t *testing.T) {
	// The app must not read the real environment.
	t.Setenv("LOG_LEVEL", "trace")
	tests := []struct {
		name      string
		env       map[string]string
		wantDebug bool
	}{
		{"nothing set", nil, false},
		{"LOG_LEVEL=debug", map[string]string{"LOG_LEVEL": "debug"}, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var got seen
			app := cli.New("demo", "Demo.")
			app.SetAction(cli.AnyArgs(record(&got)))
			app.SetEnv(func(key string) string { return tt.env[key] })
			_, fake := shelltest.New(t)

			status := app.Run(t.Context(), nil, fake.Option())

			if status != shell.ExitSuccess || got.isDebug != tt.wantDebug {
				t.Errorf(
					"exit status %d, debug %t, want debug %t",
					status,
					got.isDebug,
					tt.wantDebug,
				)
			}
		})
	}
}

func TestApp_RunUsageError(t *testing.T) {
	t.Parallel()
	app := cli.New("demo", "Demo.")
	app.SetAction(cli.NoArgs(func(context.Context, *shell.Shell) error {
		return &cli.UsageError{Err: errors.New("COLOR must be a color: red-ish")}
	}))
	_, fake := shelltest.New(t)

	status, _, stderr := clitest.Run(t, app, fake)

	if status != shell.ExitUsage {
		t.Errorf("exit status %d, want %d", status, shell.ExitUsage)
	}
	if !strings.Contains(stderr, "ERROR") ||
		!strings.Contains(strings.ToLower(stderr), "color must be a color: red-ish") ||
		strings.Contains(stderr, "ERR ") {
		t.Errorf("stderr = %q, want the message in the error box, not a log line", stderr)
	}
}

func TestApp_AddCommand(t *testing.T) {
	t.Parallel()
	app := cli.New("demo", "Demo.")
	var yes bool
	noop := cli.NoArgs(func(context.Context, *shell.Shell) error { return nil })
	app.AddCommand("sub", "Has a flag.", noop).BoolVar(&yes, "yes", false, "")

	if status := run(t, app, "sub", "--yes"); status != shell.ExitSuccess || !yes {
		t.Errorf("exit status %d, yes = %t", status, yes)
	}
}

func TestApp_Flags(t *testing.T) {
	t.Parallel()
	app := cli.New("demo", "Demo.")
	var output string
	app.Flags().StringVarP(&output, "output", "o", "", "")
	app.SetAction(cli.NoArgs(func(context.Context, *shell.Shell) error { return nil }))

	if status := run(t, app, "-o", "out"); status != shell.ExitSuccess || output != "out" {
		t.Errorf("exit status %d, output = %q", status, output)
	}
}
