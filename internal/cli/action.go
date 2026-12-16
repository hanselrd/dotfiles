package cli

import (
	"context"
	"slices"

	"github.com/spf13/cobra"

	"github.com/hanselrd/dotfiles/internal/shell"
)

type actionFunc func(ctx context.Context, sh *shell.Shell, args []string) error

// A function with one argument can never be declared on a command that accepts no argument
// or several.
type Action struct {
	args             cobra.PositionalArgs
	run              actionFunc
	requiredPrograms []string
	asksQuestions    bool
}

// A missing program ends the command with the exit status 127, before the action runs.
func (a Action) RequirePrograms(programs ...string) Action {
	a.requiredPrograms = append(slices.Clone(a.requiredPrograms), programs...)
	return a
}

// Only a command that asks questions gets -y, so no help page lists a flag that does nothing.
func (a Action) AsksQuestions() Action {
	a.asksQuestions = true
	return a
}

func NoArgs(run func(ctx context.Context, sh *shell.Shell) error) Action {
	return Action{
		args: cobra.NoArgs,
		run: func(ctx context.Context, sh *shell.Shell, _ []string) error {
			return run(ctx, sh)
		},
	}
}

// The error reads "<ARG> must …: <value>".
type ArgValidator func(arg string) error

func OneArg(
	run func(ctx context.Context, sh *shell.Shell, arg string) error,
	validators ...ArgValidator,
) Action {
	checks := []cobra.PositionalArgs{cobra.ExactArgs(1)}
	for _, validate := range validators {
		checks = append(
			checks,
			func(_ *cobra.Command, args []string) error { return validate(args[0]) },
		)
	}
	return Action{
		args: cobra.MatchAll(checks...),
		run: func(ctx context.Context, sh *shell.Shell, args []string) error {
			return run(ctx, sh, args[0])
		},
	}
}

func AnyArgs(run func(ctx context.Context, sh *shell.Shell, args []string) error) Action {
	return Action{args: cobra.ArbitraryArgs, run: run}
}
