package update

import (
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

const executableFileMode os.FileMode = 0o755

func TestEditFile(t *testing.T) {
	t.Parallel()
	dir := t.TempDir()
	path := filepath.Join(dir, "x.nix")
	writeFile(t, path, "a\n")
	if err := os.Chmod(path, executableFileMode); err != nil {
		t.Fatal(err)
	}

	if err := editFile(path, strings.ToUpper); err != nil {
		t.Fatal(err)
	}

	got, _ := os.ReadFile(path)
	info, _ := os.Stat(path)
	entries, _ := os.ReadDir(dir)
	if string(got) != "A\n" || info.Mode().Perm() != executableFileMode || len(entries) != 1 {
		t.Errorf(
			"content %q, mode %v, %d files; want %q, %v, one file",
			got,
			info.Mode().Perm(),
			len(entries),
			"A\n",
			executableFileMode,
		)
	}
}

func TestEditFile_MissingFile(t *testing.T) {
	t.Parallel()
	dir := t.TempDir()

	err := editFile(filepath.Join(dir, "absent.nix"), strings.ToUpper)

	if !errors.Is(err, fs.ErrNotExist) {
		t.Errorf("err = %v, want fs.ErrNotExist", err)
	}
	if entries, _ := os.ReadDir(dir); len(entries) != 0 {
		t.Errorf("the failed edit left files behind: %v", entries)
	}
}

func TestReplaceOnLine(t *testing.T) {
	t.Parallel()
	text := "x = 1;\ny = 1;\nz = 1;\n"
	tests := []struct {
		name string
		line int
		want string
	}{
		{"first line", 1, "x = 2;\ny = 1;\nz = 1;\n"},
		{"last line", 3, "x = 1;\ny = 1;\nz = 2;\n"},
		{"out of range changes nothing", 9, text},
		{"zero changes nothing", 0, text},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := replaceOnLine(text, "1", "2", tt.line); got != tt.want {
				t.Errorf("got %q, want %q", got, tt.want)
			}
		})
	}
}
