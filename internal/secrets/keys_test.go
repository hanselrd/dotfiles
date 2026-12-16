package secrets

import (
	"errors"
	"os"
	"path/filepath"
	"testing"
)

func TestWritePrivateKey(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		// nil: no file
		existing    *string
		wantErr     error
		wantContent string
	}{
		{"a new file", nil, nil, "KEY"},
		{"an empty placeholder", new(""), nil, "KEY"},
		{"a key is never replaced", new("OLD"), errKeyPairExists, "OLD"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			root, dir := openTestRoot(t)
			path := filepath.Join(dir, "key")
			if tt.existing != nil {
				writeFile(t, path, *tt.existing)
				// a placeholder that is too open
				if err := os.Chmod(path, publicFileMode); err != nil {
					t.Fatal(err)
				}
			}

			err := writePrivateKey(root, "key", []byte("KEY"))

			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("err = %v, want %v", err, tt.wantErr)
			}
			content, mode := readTestFile(t, path)
			if content != tt.wantContent {
				t.Errorf("content = %q, want %q", content, tt.wantContent)
			}
			if tt.wantErr == nil && mode != privateFileMode {
				t.Errorf("mode = %v, want %v", mode, privateFileMode)
			}
		})
	}
}

func TestWritePublicKey(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		// nil: no file
		existing    *string
		wantErr     error
		wantContent string
	}{
		{"a new file", nil, nil, "KEY"},
		{"an empty file is refused", new(""), errKeyPairExists, ""},
		{"a file is never replaced", new("OLD"), errKeyPairExists, "OLD"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			root, dir := openTestRoot(t)
			path := filepath.Join(dir, "key")
			if tt.existing != nil {
				writeFile(t, path, *tt.existing)
			}

			err := writePublicKey(root, "key", []byte("KEY"))

			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("err = %v, want %v", err, tt.wantErr)
			}
			content, mode := readTestFile(t, path)
			if content != tt.wantContent {
				t.Errorf("content = %q, want %q", content, tt.wantContent)
			}
			if tt.wantErr == nil && mode != publicFileMode {
				t.Errorf("mode = %v, want %v", mode, publicFileMode)
			}
		})
	}
}
