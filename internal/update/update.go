// Package update runs after the `update` flake app (modules/apps/default.nix). That app updates
// the flake inputs and the Go modules first.
package update

import (
	"context"
	"fmt"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
)

type flags struct {
	isPinUpdateSkipped bool
	isHashFixSkipped   bool
}

func New() *cli.App {
	var opts flags
	app := cli.New(
		"update",
		"Update the pinned GitHub revisions and fix fixed-output hashes",
		"update",
		"update -n -v",
		"update -N",
	)
	flagSet := app.Flags()
	flagSet.BoolVarP(&opts.isPinUpdateSkipped, "skip-git-hashes", "G", false,
		"Do not update the pinned GitHub revisions")
	flagSet.BoolVarP(&opts.isHashFixSkipped, "skip-nix-hashes", "N", false,
		"Do not fix fixed-output hashes. Skip the build of every configuration")

	app.SetAction(cli.NoArgs(func(ctx context.Context, sh *shell.Shell) error {
		return run(ctx, sh, opts)
	}).RequirePrograms("git", "nix"))
	return app
}

func run(ctx context.Context, sh *shell.Shell, opts flags) error {
	if opts.isPinUpdateSkipped && opts.isHashFixSkipped {
		return nil
	}
	if !opts.isPinUpdateSkipped {
		if err := updatePins(ctx, sh); err != nil {
			return fmt.Errorf("updating pins: %w", err)
		}
	}
	if !opts.isHashFixSkipped {
		if err := fixHashes(ctx, sh); err != nil {
			return fmt.Errorf("fixing Nix hashes: %w", err)
		}
	}
	return nil
}
