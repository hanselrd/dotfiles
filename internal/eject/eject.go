// Package eject swaps "/nix/store/" and the first hash characters of each store path for a prefix
// of the same length. Binaries and scripts then work without a new build.
package eject

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"slices"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

const shortCommitLength = 6

var errUnknownHomeConfig = errors.New("unknown home configuration")

type flags struct {
	outputPrefix string
}

func New() *cli.App {
	var opts flags
	app := cli.New("eject HOME", "Relocate a home configuration closure out of /nix/store",
		"eject delacruz@infinity",
		"eject -n -v delacruz@infinity",
		"eject -o /opt/nix/_/pinned delacruz@infinity",
	)
	app.Flags().
		StringVarP(
			&opts.outputPrefix, "output", "o", "",
			"New prefix of the store paths (default: ~/.nix/_/<commit>)",
		)

	app.SetAction(cli.OneArg(func(ctx context.Context, sh *shell.Shell, homeConfig string) error {
		userHome, err := os.UserHomeDir()
		if err != nil {
			return fmt.Errorf("finding the home directory: %w", err)
		}
		return run(ctx, sh, app.ErrWriter(), userHome, homeConfig, opts)
	}).RequirePrograms("cp", "git", "grep", "ln", "nix", "nix-store", "sed", "tar", "zstd").
		AsksQuestions())
	return app
}

func run(
	ctx context.Context,
	sh *shell.Shell,
	out io.Writer,
	userHome, homeConfig string,
	opts flags,
) error {
	commit, err := git.FindShortHeadCommit(ctx, sh, shortCommitLength)
	if err != nil {
		return fmt.Errorf("reading the commit: %w", err)
	}
	relocation, err := newRelocation(resolvePrefix(opts.outputPrefix, userHome, commit))
	if err != nil {
		return &cli.UsageError{Err: err}
	}
	if err := requireHomeConfig(ctx, sh, homeConfig); err != nil {
		return err
	}
	if err := terminal.RequireConfirmation(
		ctx,
		sh,
		fmt.Sprintf("Install %s from %s?", homeConfig, relocation.prefix),
		"Overwrites files in "+userHome+" and replaces "+filepath.Join(userHome, profileLinkName),
	); err != nil {
		return err
	}

	closure, err := buildHomeClosure(ctx, sh, userHome, homeConfig)
	if err != nil {
		return fmt.Errorf("building the home configuration: %w", err)
	}
	if err := relocateClosure(ctx, sh, relocation, closure); err != nil {
		return err
	}
	archive, err := createArchiveFile(sh, os.TempDir(), commit)
	if err != nil {
		return fmt.Errorf("creating the archive file: %w", err)
	}
	if err := createArchive(ctx, sh, out, archive, relocation.prefix); err != nil {
		return errors.Join(fmt.Errorf("creating the archive: %w", err), removeArchiveFile(archive))
	}
	if err := installHome(ctx, sh, userHome, relocation, closure); err != nil {
		return fmt.Errorf("installing the home files: %w", err)
	}
	return nil
}

func relocateClosure(
	ctx context.Context,
	sh *shell.Shell,
	relocation relocation,
	closure homeClosure,
) error {
	if err := copyClosure(ctx, sh, relocation, closure.storePaths); err != nil {
		return fmt.Errorf("copying the closure: %w", err)
	}
	relocated := lo.Map(
		closure.storePaths,
		func(path string, _ int) string { return relocation.relocate(path) },
	)
	if err := rewriteReferences(ctx, sh, relocation, relocated); err != nil {
		return fmt.Errorf("rewriting store references: %w", err)
	}
	return nil
}

func resolvePrefix(prefix, userHome, commit string) string {
	return cmp.Or(prefix, filepath.Join(userHome, ".nix", "_", commit))
}

func requireHomeConfig(ctx context.Context, sh *shell.Shell, homeConfig string) error {
	names, err := nix.ListHomeConfigs(ctx, sh)
	if err != nil {
		return fmt.Errorf("listing the home configurations: %w", err)
	}
	if !slices.Contains(names, homeConfig) {
		return &cli.UsageError{Err: fmt.Errorf("%w: %s", errUnknownHomeConfig, homeConfig)}
	}
	return nil
}
