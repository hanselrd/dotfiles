package update

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell"
)

var errHashStillWrong = errors.New("hash still wrong after replacing it")

type hashFixer struct {
	sh             *shell.Shell
	replacedBefore map[nix.HashMismatch]bool
}

func newHashFixer(sh *shell.Shell) *hashFixer {
	return &hashFixer{sh: sh, replacedBefore: map[nix.HashMismatch]bool{}}
}

func (f *hashFixer) replaceHash(ctx context.Context, mismatch nix.HashMismatch) error {
	files, err := git.ListMatchingFiles(ctx, f.sh, mismatch.Specified, nixFilePathspec)
	if err != nil {
		return err
	}
	for _, file := range files {
		if err := ctx.Err(); err != nil {
			return err
		}
		description := fmt.Sprintf(
			"replace %s with %s in %s",
			mismatch.Specified,
			mismatch.Actual,
			file,
		)
		equivalent := f.sh.Command("sed", "-i", "-e",
			"s|"+mismatch.Specified+"|"+mismatch.Actual+"|g", "--", file).String()
		if !f.sh.ShouldProceed(ctx, description, "command", equivalent) {
			continue
		}
		err := editFile(file, func(text string) string {
			return strings.ReplaceAll(text, mismatch.Specified, mismatch.Actual)
		})
		if err != nil {
			return err
		}
	}
	return nil
}

// fixMismatches returns errHashStillWrong for a hash that it replaced before, because Nix
// still reports that hash as wrong.
func (f *hashFixer) fixMismatches(ctx context.Context, mismatches []nix.HashMismatch) error {
	for _, mismatch := range mismatches {
		if err := ctx.Err(); err != nil {
			return err
		}
		if f.replacedBefore[mismatch] {
			return fmt.Errorf("%w: %s → %s",
				errHashStillWrong, mismatch.Specified, mismatch.Actual)
		}
		f.replacedBefore[mismatch] = true
		if err := f.replaceHash(ctx, mismatch); err != nil {
			return err
		}
		message := "hash fixed"
		if f.sh.IsDryRun() {
			message = "hash would be fixed"
		}
		f.sh.Logger().InfoContext(ctx, message, "from", mismatch.Specified, "to", mismatch.Actual)
	}
	return nil
}

// Nix reports a wrong builtins.fetchTree hash while it evaluates and a wrong fixed-output hash
// while it builds. Any other error is the result.
func (f *hashFixer) retryFixingHashes(ctx context.Context, attempt func() error) error {
	for {
		err := attempt()
		commandError, ok := errors.AsType[*shell.CommandError](err)
		if !ok {
			return err
		}
		mismatches := nix.ParseHashMismatches(commandError.Stderr)
		if len(mismatches) == 0 {
			return err
		}
		if err := f.fixMismatches(ctx, mismatches); err != nil {
			return err
		}
		if f.sh.IsDryRun() {
			// Nothing changed, so the next attempt would fail in the same way.
			return nil
		}
	}
}

func (f *hashFixer) buildFixingHashes(ctx context.Context, command *shell.Command) error {
	if f.sh.IsDryRun() {
		return command.Run(ctx)
	}
	// Run does not capture stderr, so only ReadResult puts the hash lines of nix into the
	// CommandError.
	return f.retryFixingHashes(ctx, func() error {
		_, err := command.ReadResult(ctx)
		return err
	})
}

// goPackageInstallable is in the build because its vendorHash is a fixed-output hash too.
const goPackageInstallable = ".#dotfiles-with-secrets"

// fixHashes uses one `nix build`. Nix evaluates once, builds in parallel, and reports every
// wrong hash together.
func fixHashes(ctx context.Context, sh *shell.Shell) error {
	fixer := newHashFixer(sh)
	// A stale hash of a builtins.fetchTree pin makes the evaluation fail. For this reason, the
	// listing is inside the fix loop.
	var installables []string
	err := fixer.retryFixingHashes(ctx, func() (err error) {
		installables, err = nix.ListSupportedInstallables(ctx, sh)
		return err
	})
	if err != nil {
		return err
	}
	args := slices.Concat(
		[]string{"build", "--impure", "--no-link", "--keep-going"},
		installables,
		[]string{goPackageInstallable},
	)
	return fixer.buildFixingHashes(ctx, sh.Command("nix", args...))
}
