package eject

import (
	"context"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

const (
	archiveNamePrefix = "eject-deps-"
	archiveExtension  = ".tar.zst"
)

// security: an unpredictable name stops another user from planting a link at the path.
func createArchiveFile(sh *shell.Shell, dir, commit string) (string, error) {
	if sh.IsDryRun() {
		return filepath.Join(dir, archiveNamePrefix+commit+archiveExtension), nil
	}
	file, err := os.CreateTemp(dir, archiveNamePrefix+"*"+archiveExtension)
	if err != nil {
		return "", err
	}
	return file.Name(), file.Close()
}

// A dry run creates no archive, so a missing file is not an error.
func removeArchiveFile(archive string) error {
	if err := os.Remove(archive); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("removing the incomplete archive: %w", err)
	}
	return nil
}

func findApparentTreeSize(ctx context.Context, root string) (int64, error) {
	var total int64
	err := filepath.WalkDir(root, func(path string, entry fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if err := ctx.Err(); err != nil {
			return err
		}
		info, err := entry.Info()
		if err != nil {
			return fmt.Errorf("reading the size of %s: %w", path, err)
		}
		total += info.Size()
		return nil
	})
	return total, err
}

func createArchive(
	ctx context.Context,
	sh *shell.Shell,
	out io.Writer,
	archive, tree string,
) error {
	pack := sh.Pipeline(
		sh.Command("tar", "-cPf", "-", "--", tree),
		sh.Command("zstd", "-T0", "-qf", "-o", archive),
	)
	if sh.IsDryRun() {
		return pack.Run(ctx)
	}
	total, err := findApparentTreeSize(ctx, tree)
	if err != nil {
		return fmt.Errorf("measuring %s: %w", tree, err)
	}
	if err := runWithProgress(ctx, pack, terminal.NewProgress(out, "archive", total)); err != nil {
		return err
	}
	sh.Logger().InfoContext(ctx, "archive written", "path", archive)
	return nil
}

func runWithProgress(
	ctx context.Context,
	pipeline *shell.Pipeline,
	progress *terminal.Progress,
) error {
	stop := progress.Start(ctx)
	defer stop()
	return pipeline.OnProgress(progress.Add).Run(ctx)
}
