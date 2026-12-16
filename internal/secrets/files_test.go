package secrets

import (
	"os"
	"path/filepath"
	"testing"
)

func TestWritePrivateFile(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		// 0 means the file does not exist yet.
		existing os.FileMode
		before   string
		want     os.FileMode
	}{
		{"new file", 0, "", privateFileMode},
		{
			"existing file that others can read",
			publicFileMode,
			"old text that is longer",
			privateFileMode,
		},
		{
			"existing executable keeps the owner bit",
			executableFileMode,
			"#!/bin/sh\n",
			privateExecutableMode,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			root, dir := openTestRoot(t)
			path := filepath.Join(dir, "sub", "token")
			if tt.existing != 0 {
				if err := os.MkdirAll(filepath.Dir(path), dirMode); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(path, []byte(tt.before), tt.existing); err != nil {
					t.Fatal(err)
				}
				if err := os.Chmod(path, tt.existing); err != nil {
					t.Fatal(err)
				}
			}

			if err := writePrivateFile(root, "sub/token", []byte("new\n")); err != nil {
				t.Fatal(err)
			}

			got, err := os.ReadFile(path)
			if err != nil || string(got) != "new\n" {
				t.Errorf("content = %q, %v", got, err)
			}
			info, err := os.Stat(path)
			if err != nil {
				t.Fatal(err)
			}
			if info.Mode().Perm() != tt.want {
				t.Errorf("mode = %v, want %v", info.Mode().Perm(), tt.want)
			}
		})
	}
}

func TestWritePrivateFile_LinkOutsideRoot(t *testing.T) {
	t.Parallel()
	root, dir := openTestRoot(t)
	outside := filepath.Join(t.TempDir(), "target")
	if err := os.WriteFile(outside, []byte("untouched"), publicFileMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(outside, filepath.Join(dir, "token")); err != nil {
		t.Fatal(err)
	}

	if err := writePrivateFile(root, "token", []byte("secret\n")); err == nil {
		t.Error("want an error for a link that leaves the secrets directory")
	}

	if got, _ := os.ReadFile(outside); string(got) != "untouched" {
		t.Errorf("the file outside the root changed: %q", got)
	}
}

func TestWritePrivateFile_ReplacesTheFile(t *testing.T) {
	t.Parallel()
	root, dir := openTestRoot(t)
	path := filepath.Join(dir, "token")
	if err := os.WriteFile(path, []byte("old\n"), privateFileMode); err != nil {
		t.Fatal(err)
	}
	oldInode := filepath.Join(t.TempDir(), "old-inode")
	if err := os.Link(path, oldInode); err != nil {
		t.Fatal(err)
	}

	if err := writePrivateFile(root, "token", []byte("new\n")); err != nil {
		t.Fatal(err)
	}

	if got, _ := os.ReadFile(oldInode); string(got) != "old\n" {
		t.Errorf("the old file changed in place: %q", got)
	}
	entries, err := os.ReadDir(dir)
	if err != nil || len(entries) != 1 {
		t.Errorf("directory = %v, %v; want only the token", entries, err)
	}
}

func TestWritePrivateFile_FailureKeepsTheOldFile(t *testing.T) {
	t.Parallel()
	if os.Geteuid() == 0 {
		t.Skip("root ignores directory permissions")
	}
	root, dir := openTestRoot(t)
	path := filepath.Join(dir, "token")
	if err := os.WriteFile(path, []byte("old\n"), privateFileMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(dir, readOnlyDirMode); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.Chmod(dir, ownerDirMode) })

	if err := writePrivateFile(root, "token", []byte("new\n")); err == nil {
		t.Fatal("want an error when the directory is read-only")
	}

	if got, _ := os.ReadFile(path); string(got) != "old\n" {
		t.Errorf("content = %q, want the old content", got)
	}
}
