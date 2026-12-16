package secrets

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"slices"
	"strings"

	"github.com/dustin/go-humanize/english"
	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/shell"
)

const GroupAndOtherBits = 0o077

// hardenExposedFiles asks no question, because the change only removes access.
func hardenExposedFiles(
	ctx context.Context,
	sh *shell.Shell,
	operation operation,
	workspace workspace,
	secrets []secret,
) error {
	names := slices.Concat(workspace.privateKeys, lo.FilterMap(
		secrets,
		func(secret secret, _ int) (string, bool) { return secret.name, secret.hasPlaintext },
	))
	exposed, err := findExposed(workspace.root, names)
	if err != nil {
		return err
	}
	if len(exposed) == 0 {
		return nil
	}

	exposedNames := lo.Map(exposed, func(file exposedFile, _ int) string { return file.name })
	fix := sh.Command("chmod", slices.Concat([]string{"go-rwx", "--"}, exposedNames)...).
		Dir(workspace.secretsDir).
		String()
	if operation.isReadOnly() {
		sh.Logger().WarnContext(ctx, "other users can read files",
			"files", strings.Join(exposedNames, ", "), "command", fix)
		return nil
	}
	count := english.Plural(len(exposed), "file", "")
	if !sh.ShouldProceed(ctx, "make "+count+" private", "command", fix) {
		return nil
	}
	for _, file := range exposed {
		if err := workspace.root.Chmod(file.name, file.mode&^GroupAndOtherBits); err != nil {
			return fmt.Errorf("making %s private: %w", file.name, err)
		}
	}
	sh.Logger().InfoContext(ctx, "made "+count+" private", "command", fix)
	return nil
}

type exposedFile struct {
	name string
	mode fs.FileMode
}

func findExposed(root *os.Root, names []string) ([]exposedFile, error) {
	var exposed []exposedFile
	for _, name := range names {
		info, err := root.Stat(name)
		if errors.Is(err, fs.ErrNotExist) {
			continue
		}
		if err != nil {
			return nil, fmt.Errorf("checking the mode of %s: %w", name, err)
		}
		if mode := info.Mode().Perm(); mode&GroupAndOtherBits != 0 {
			exposed = append(exposed, exposedFile{name: name, mode: mode})
		}
	}
	return exposed, nil
}
