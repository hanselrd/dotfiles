package secrets

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	testPrivateKey = "AGE-SECRET-KEY-PQ-1PRIVATE"
	testPublicKey  = "age1pq1public"
)

func answerAgeKeygen(fake *shelltest.Fake, onDerive func()) {
	answerAgeKeygenWith(fake, testPrivateKey, testPublicKey, onDerive)
}

func answerAgeKeygenWith(fake *shelltest.Fake, privateKey, publicKey string, onDerive func()) {
	fake.Answer("age-keygen", func(call shelltest.Call) shelltest.Reply {
		switch {
		case slices.Equal(call.Argv, []string{"age-keygen", "-y"}):
			if onDerive != nil {
				onDerive()
			}
			if call.Stdin != privateKey+"\n" {
				return shelltest.Reply{ExitCode: exitAgeFailure, Stderr: "wrong input"}
			}
			return shelltest.Reply{Stdout: publicKey + "\n"}
		case slices.Equal(call.Argv, []string{"age-keygen", "-pq"}):
			return shelltest.Reply{Stdout: privateKey + "\n"}
		}
		return shelltest.Reply{ExitCode: exitAgeUsage, Stderr: "want -pq"}
	})
}

func readTestFile(t *testing.T, path string) (string, os.FileMode) {
	t.Helper()
	content, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	info, err := os.Stat(path)
	if err != nil {
		t.Fatal(err)
	}
	return string(content), info.Mode().Perm()
}

func TestKeygen(t *testing.T) {
	t.Parallel()

	t.Run("an existing public key stops before any key is made", func(t *testing.T) {
		t.Parallel()
		root := t.TempDir()
		writeFile(t, filepath.Join(root, "secrets", "keys", "blue.pub"), "age1pq1x\n")
		sh, fake := shelltest.New(t, shell.WithUnattended())
		fake.Answer("git", shelltest.Succeed(root+"\n"))

		err := keygen(t.Context(), sh, "blue")

		if !errors.Is(err, errKeyPairExists) {
			t.Errorf("err = %v, want errKeyPairExists", err)
		}
		if calls := fake.Calls("age-keygen"); len(calls) != 0 {
			t.Errorf("age-keygen ran despite the existing key: %+v", calls)
		}
	})

	t.Run("a dry run creates no file and shows the post-quantum flag", func(t *testing.T) {
		t.Parallel()
		root := t.TempDir()
		sh, fake := shelltest.NewDryRun(t, shell.WithUnattended())
		fake.Answer("git", shelltest.Succeed(root+"\n"))

		if err := keygen(t.Context(), sh, "blue"); err != nil {
			t.Fatal(err)
		}
		if _, err := os.Stat(filepath.Join(root, "secrets")); !os.IsNotExist(err) {
			t.Errorf("a dry run created files: %v", err)
		}
		want := "age-keygen -pq -o keys/blue.key"
		if logs := strings.Join(fake.Logs(), "\n"); !strings.Contains(logs, want) {
			t.Errorf("logs = %q, want the command %q", logs, want)
		}
	})

	t.Run("a classic key is refused and nothing is written", func(t *testing.T) {
		t.Parallel()
		const classicPrivateKey = "AGE-SECRET-KEY-1CLASSICMARKER"
		tests := []struct {
			name       string
			privateKey string
			publicKey  string
		}{
			{"a classic private key", classicPrivateKey, testPublicKey},
			{"a classic public key", testPrivateKey, "age1classicpublic"},
		}
		for _, tt := range tests {
			t.Run(tt.name, func(t *testing.T) {
				t.Parallel()
				root := t.TempDir()
				keys := filepath.Join(root, "secrets", "keys")
				writeFile(t, filepath.Join(keys, "blue.key"), "")
				sh, fake := shelltest.New(t, shell.WithUnattended())
				fake.Answer("git", shelltest.Succeed(root+"\n"))
				answerAgeKeygenWith(fake, tt.privateKey, tt.publicKey, nil)

				err := keygen(t.Context(), sh, "blue")

				if !errors.Is(err, errNotPostQuantum) {
					t.Fatalf("err = %v, want errNotPostQuantum", err)
				}
				if strings.Contains(err.Error(), "CLASSICMARKER") ||
					strings.Contains(strings.Join(fake.Logs(), "\n"), "CLASSICMARKER") {
					t.Error("the key text reached the error or the log")
				}
				if content, _ := readTestFile(t, filepath.Join(keys, "blue.key")); content != "" {
					t.Errorf("private key = %q, want the empty placeholder", content)
				}
				if _, err := os.Stat(filepath.Join(keys, "blue.pub")); !os.IsNotExist(err) {
					t.Errorf("a public key exists: %v", err)
				}
			})
		}
	})

	t.Run("the keys get their modes, also over a placeholder that is too open", func(t *testing.T) {
		t.Parallel()
		root := t.TempDir()
		keys := filepath.Join(root, "secrets", "keys")
		writeFile(t, filepath.Join(keys, "blue.key"), "")
		if err := os.Chmod(filepath.Join(keys, "blue.key"), publicFileMode); err != nil {
			t.Fatal(err)
		}
		sh, fake := shelltest.New(t, shell.WithUnattended())
		fake.Answer("git", shelltest.Succeed(root+"\n"))
		answerAgeKeygen(fake, nil)

		if err := keygen(t.Context(), sh, "blue"); err != nil {
			t.Fatal(err)
		}

		if content, mode := readTestFile(
			t,
			filepath.Join(keys, "blue.key"),
		); content != testPrivateKey+"\n" ||
			mode != privateFileMode {
			t.Errorf(
				"private key = %q (%v), want the key with mode %v",
				content,
				mode,
				privateFileMode,
			)
		}
		if content, mode := readTestFile(
			t,
			filepath.Join(keys, "blue.pub"),
		); content != testPublicKey+"\n" ||
			mode != publicFileMode {
			t.Errorf(
				"public key = %q (%v), want the key with mode %v",
				content,
				mode,
				publicFileMode,
			)
		}
	})

	t.Run("a failure to derive the public key leaves no private key", func(t *testing.T) {
		t.Parallel()
		root := t.TempDir()
		keys := filepath.Join(root, "secrets", "keys")
		writeFile(t, filepath.Join(keys, "blue.key"), "")
		sh, fake := shelltest.New(t, shell.WithUnattended())
		fake.Answer("git", shelltest.Succeed(root+"\n"))
		fake.Answer("age-keygen", func(call shelltest.Call) shelltest.Reply {
			if slices.Contains(call.Argv, "-y") {
				return shelltest.Reply{ExitCode: exitAgeFailure, Stderr: "broken"}
			}
			return shelltest.Reply{Stdout: testPrivateKey + "\n"}
		})

		if err := keygen(t.Context(), sh, "blue"); err == nil {
			t.Fatal("want an error")
		}

		if content, _ := readTestFile(t, filepath.Join(keys, "blue.key")); content != "" {
			t.Errorf("private key = %q, want the empty placeholder", content)
		}
		if _, err := os.Stat(filepath.Join(keys, "blue.pub")); !os.IsNotExist(err) {
			t.Errorf("a public key exists: %v", err)
		}
	})

	t.Run("a failure to write the public key empties the private key again", func(t *testing.T) {
		t.Parallel()
		root := t.TempDir()
		keys := filepath.Join(root, "secrets", "keys")
		writeFile(t, filepath.Join(keys, "blue.key"), "")
		sh, fake := shelltest.New(t, shell.WithUnattended())
		fake.Answer("git", shelltest.Succeed(root+"\n"))
		answerAgeKeygen(fake, func() {
			// another process was faster
			writeFile(t, filepath.Join(keys, "blue.pub"), "age1pq1other\n")
		})

		err := keygen(t.Context(), sh, "blue")

		if !errors.Is(err, errKeyPairExists) {
			t.Errorf("err = %v, want errKeyPairExists", err)
		}
		if content, _ := readTestFile(t, filepath.Join(keys, "blue.key")); content != "" {
			t.Errorf("private key = %q, want the empty placeholder", content)
		}
		if content, _ := readTestFile(
			t,
			filepath.Join(keys, "blue.pub"),
		); content != "age1pq1other\n" {
			t.Errorf("public key = %q, the program replaced a key", content)
		}
	})
}

func TestWriteKeyPair_EmptiesThePrivateKeyWhenThePublicKeyFails(t *testing.T) {
	t.Parallel()
	root, dir := openTestRoot(t)
	writeFile(t, filepath.Join(dir, "keys", "blue.pub"), "age1pq1other\n")

	err := writeKeyPair(root, "keys/blue.key", "keys/blue.pub", "SECRET", "age1pq1new")

	if !errors.Is(err, errKeyPairExists) {
		t.Fatalf("err = %v, want errKeyPairExists", err)
	}
	if content, _ := readTestFile(t, filepath.Join(dir, "keys", "blue.key")); content != "" {
		t.Errorf("private key = %q, want an empty placeholder so the next try can start", content)
	}
	if content, _ := readTestFile(
		t,
		filepath.Join(dir, "keys", "blue.pub"),
	); content != "age1pq1other\n" {
		t.Errorf("public key = %q, the program replaced a key", content)
	}
}
