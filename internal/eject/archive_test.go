package eject

import (
	"io"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	privateDirMode  = 0o750
	privateFileMode = 0o600
)

func TestFindApparentTreeSize(t *testing.T) {
	t.Parallel()
	dir := t.TempDir()
	if err := os.MkdirAll(filepath.Join(dir, "a"), privateDirMode); err != nil {
		t.Fatal(err)
	}
	sizes := map[string]int{filepath.Join("a", "one"): 1000, "two": 234}
	fileTotal := 0
	for path, size := range sizes {
		fileTotal += size
		if err := os.WriteFile(
			filepath.Join(dir, path),
			make([]byte, size),
			privateFileMode,
		); err != nil {
			t.Fatal(err)
		}
	}
	got, err := findApparentTreeSize(t.Context(), dir)
	if err != nil {
		t.Fatal(err)
	}
	if got < int64(fileTotal) {
		t.Errorf("findApparentTreeSize = %d, want at least %d", got, fileTotal)
	}
}

func TestCreateArchiveFile(t *testing.T) {
	t.Parallel()
	t.Run("a dry run only names it", func(t *testing.T) {
		t.Parallel()
		sh, _ := shelltest.NewDryRun(t)
		path, err := createArchiveFile(sh, t.TempDir(), "dryrun1")
		if err != nil || !strings.HasSuffix(path, "eject-deps-dryrun1.tar.zst") {
			t.Fatalf("got %q, %v", path, err)
		}
		if _, err := os.Stat(path); err == nil {
			t.Error("a dry run created the archive")
		}
	})
	t.Run("a real run creates distinct unpredictable files", func(t *testing.T) {
		t.Parallel()
		sh, _ := shelltest.New(t)
		dir := t.TempDir()
		first, err := createArchiveFile(sh, dir, "abc123")
		if err != nil {
			t.Fatal(err)
		}
		second, err := createArchiveFile(sh, dir, "abc123")
		if err != nil {
			t.Fatal(err)
		}
		if first == second || strings.Contains(first, "abc123") {
			t.Errorf("paths should be unpredictable and distinct: %s %s", first, second)
		}
		if _, err := os.Stat(first); err != nil {
			t.Errorf("the file was not created: %v", err)
		}
	})
}

func TestCreateArchiveFile_MissingDirectory(t *testing.T) {
	t.Parallel()
	sh, _ := shelltest.New(t)

	if _, err := createArchiveFile(sh, filepath.Join(t.TempDir(), "absent"), "abc123"); err == nil {
		t.Error("want an error for a directory that does not exist")
	}
}

func TestCreateArchive(t *testing.T) {
	t.Parallel()
	tree := t.TempDir()
	if err := os.WriteFile(
		filepath.Join(tree, "file"),
		make([]byte, 100),
		privateFileMode,
	); err != nil {
		t.Fatal(err)
	}
	tests := []struct {
		name    string
		isDry   bool
		want    []string
		wantRan bool
	}{
		{
			"a real run packs the tree",
			false,
			[]string{"tar -cPf - -- " + tree, "zstd -T0 -qf -o /out/a.tar.zst"},
			true,
		},
		{"a dry run only plans", true, nil, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			newShell := shelltest.New
			if tt.isDry {
				newShell = shelltest.NewDryRun
			}
			sh, fake := newShell(t)
			fake.Answer("tar", shelltest.Succeed("data"))
			fake.Answer("zstd", shelltest.Succeed(""))

			err := createArchive(t.Context(), sh, io.Discard, "/out/a.tar.zst", tree)
			if err != nil {
				t.Fatal(err)
			}
			if got := fake.Commands(); !slices.Equal(got, tt.want) {
				t.Errorf("commands = %q, want %q", got, tt.want)
			}
			if !tt.isDry && !slices.Contains(fake.Messages(), "archive written") {
				t.Errorf("messages = %q, want the archive to be reported", fake.Messages())
			}
		})
	}
}
