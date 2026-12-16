package cli_test

import (
	"context"
	"errors"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/cli/clitest"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestAction_RequirePrograms(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		missing    []string
		wantStatus int
		wantRan    bool
		wantStderr string
	}{
		{name: "all programs installed", wantStatus: shell.ExitSuccess, wantRan: true},
		{
			name:       "a missing program stops the action before it starts",
			missing:    []string{"agenix"},
			wantStatus: shell.ExitNotFound,
			wantStderr: "command not found: agenix",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			var ran bool
			app := cli.New("demo", "Demo.")
			app.SetAction(cli.NoArgs(func(context.Context, *shell.Shell) error {
				ran = true
				return nil
			}).RequirePrograms("age", "agenix"))
			_, fake := shelltest.New(t)
			fake.Uninstall(tt.missing...)

			status, _, stderr := clitest.Run(t, app, fake)

			if status != tt.wantStatus {
				t.Errorf("exit status %d, want %d", status, tt.wantStatus)
			}
			if ran != tt.wantRan {
				t.Errorf("action ran = %t, want %t", ran, tt.wantRan)
			}
			if !strings.Contains(stderr, tt.wantStderr) {
				t.Errorf("stderr = %q, want it to contain %q", stderr, tt.wantStderr)
			}
		})
	}
}

func TestAction_Arguments(t *testing.T) {
	t.Parallel()
	errBad := errors.New("bad is not acceptable")
	rejectBad := func(arg string) error {
		if arg == "bad" {
			return errBad
		}
		return nil
	}
	tests := []struct {
		name       string
		args       []string
		wantStatus int
		wantRan    bool
		wantArgs   []string
	}{
		{"none takes none", []string{"none"}, shell.ExitSuccess, true, nil},
		{"none rejects one", []string{"none", "x"}, shell.ExitUsage, false, nil},
		{"one takes one", []string{"one", "x"}, shell.ExitSuccess, true, []string{"x"}},
		{"one rejects zero", []string{"one"}, shell.ExitUsage, false, nil},
		{"one rejects two", []string{"one", "x", "y"}, shell.ExitUsage, false, nil},
		{"one runs its validators first", []string{"one", "bad"}, shell.ExitUsage, false, nil},
		{"any takes zero", []string{"any"}, shell.ExitSuccess, true, []string{}},
		{
			"any takes several",
			[]string{"any", "x", "y"},
			shell.ExitSuccess,
			true,
			[]string{"x", "y"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			var ran bool
			var gotArgs []string
			app := cli.New("demo", "Demo.")
			app.AddCommand("none", "No arguments.",
				cli.NoArgs(func(context.Context, *shell.Shell) error { ran = true; return nil }))
			app.AddCommand("one ARG", "One argument.", cli.OneArg(
				func(_ context.Context, _ *shell.Shell, arg string) error {
					ran, gotArgs = true, []string{arg}
					return nil
				},
				rejectBad,
			))
			app.AddCommand("any [ARG...]", "Any arguments.",
				cli.AnyArgs(func(_ context.Context, _ *shell.Shell, args []string) error {
					ran, gotArgs = true, args
					return nil
				}))

			if got := run(t, app, tt.args...); got != tt.wantStatus {
				t.Errorf("exit status %d, want %d", got, tt.wantStatus)
			}
			if ran != tt.wantRan {
				t.Errorf("ran = %t, want %t", ran, tt.wantRan)
			}
			if tt.wantArgs != nil && !slices.Equal(gotArgs, tt.wantArgs) {
				t.Errorf("args = %q, want %q", gotArgs, tt.wantArgs)
			}
		})
	}
}
