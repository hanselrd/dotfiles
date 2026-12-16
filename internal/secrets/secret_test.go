package secrets

import (
	"context"
	"fmt"
	"log/slog"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestLoadSecret(t *testing.T) {
	t.Parallel()
	fix := newWorkspaceFixture(t)
	fix.write(t, "new", "plain")
	fix.write(t, "empty-plain", "")
	fix.write(t, "locked.age", foreignKeyHeader+"\ndata")
	fix.write(t, "age-only.age", openableHeader+"\nsecret\n")
	fix.write(t, "age-only", "")
	fix.write(t, "same.age", openableHeader+"\nsecret\n")
	fix.write(t, "same", "secret\n")
	fix.write(t, "changed.age", openableHeader+"\nold\n")
	fix.write(t, "changed", "new\n")
	sh, fake := shelltest.New(t)
	fake.Answer("age", fakeAge)

	tests := []struct {
		name      string
		want      state
		plaintext string
		decrypted string
	}{
		{"new", statePlaintextOnly, "plain", ""},
		{"empty-plain", stateAbsent, "", ""},
		{"missing", stateAbsent, "", ""},
		{"locked", stateNoKey, "", ""},
		{"age-only", stateEncryptedOnly, "", "secret\n"},
		{"same", stateInSync, "", ""},
		{"changed", stateChanged, "new\n", "old\n"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := loadSecret(t.Context(), sh, fix.workspace, tt.name)
			if err != nil {
				t.Fatal(err)
			}
			if got.state != tt.want || string(got.plaintext) != tt.plaintext ||
				string(got.decrypted) != tt.decrypted {
				t.Errorf("got state %v plaintext %q decrypted %q, want %v %q %q",
					got.state, got.plaintext, got.decrypted, tt.want, tt.plaintext, tt.decrypted)
			}
		})
	}
}

func TestLoadSecret_NoPlaintextInLog(t *testing.T) {
	t.Parallel()
	fix := newWorkspaceFixture(t)
	fix.write(t, "token.age", openableHeader+"\nhunter2")
	sh, fake := shelltest.New(t)
	fake.Answer("age", fakeAge)

	if _, err := loadSecret(t.Context(), sh, fix.workspace, "token"); err != nil {
		t.Fatal(err)
	}
	for _, message := range fake.Messages() {
		if strings.Contains(message, "hunter2") {
			t.Errorf("plaintext leaked into the log: %q", message)
		}
	}
}

func TestLoadSecret_UnreadableFile(t *testing.T) {
	if os.Geteuid() == 0 {
		t.Skip("root can read everything")
	}
	fix := newWorkspaceFixture(t)
	fix.write(t, "sub/token.age", openableHeader+"\nsecret")
	if err := os.Chmod(filepath.Join(fix.secretsDir, "sub"), 0); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.Chmod(filepath.Join(fix.secretsDir, "sub"), privateDirMode) })
	sh, _ := shelltest.New(t)

	if got, err := loadSecret(t.Context(), sh, fix.workspace, "sub/token"); err == nil {
		t.Errorf("classified as %v, want the permission error", got.state)
	}
}

func TestLoadSecret_Interrupt(t *testing.T) {
	fix := newWorkspaceFixture(t)
	fix.write(t, "token.age", openableHeader+"\nsecret")
	sh, fake := shelltest.New(t)
	fake.Answer("age", fakeAge)
	ctx, cancel := context.WithCancel(t.Context())
	cancel()

	if _, err := loadSecret(ctx, sh, fix.workspace, "token"); err == nil {
		t.Error("a canceled decryption was reported as a missing key")
	}
}

func TestLoadSecret_LinkOutsideSecretsDir(t *testing.T) {
	t.Parallel()
	fix := newWorkspaceFixture(t)
	outside := filepath.Join(t.TempDir(), "target")
	if err := os.WriteFile(outside, []byte("not a secret"), privateFileMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(outside, filepath.Join(fix.secretsDir, "token")); err != nil {
		t.Fatal(err)
	}
	sh, _ := shelltest.New(t)

	got, err := loadSecret(t.Context(), sh, fix.workspace, "token")

	if err == nil {
		t.Errorf("classified as %v with plaintext %q, want an error", got.state, got.plaintext)
	}
}

func TestLoadSecret_CorruptEncrypted(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		content string
	}{
		{"empty file", ""},
		{"not an age file", "junk\n"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			fix := newWorkspaceFixture(t, "broken")
			fix.write(t, "broken.age", tt.content)
			sh, fake := shelltest.New(t)
			fake.Answer("age", fakeAge)

			_, err := loadSecret(t.Context(), sh, fix.workspace, "broken")

			if err == nil ||
				!strings.Contains(err.Error(), "decrypting broken: failed to read header") {
				t.Errorf("err = %v, want the reason that age gives", err)
			}
		})
	}
}

func TestSecret_NeverPrintsItsBytes(t *testing.T) {
	t.Parallel()
	const marker = "SECRETMARKER"
	s := secret{
		name:         "token",
		state:        stateChanged,
		hasPlaintext: true,
		plaintext:    []byte(marker),
		decrypted:    []byte(marker),
	}
	var logged strings.Builder
	slog.New(slog.NewTextHandler(&logged, nil)).Info("loaded", "secret", s)

	outputs := []string{
		logged.String(),
		fmt.Sprintf("%v", s),
		fmt.Sprintf("%+v", s),
		fmt.Sprintf("%#v", s),
		fmt.Sprintf("%v", &s),
		fmt.Sprintf("%s", s),
	}
	for _, output := range outputs {
		if strings.Contains(output, marker) || strings.Contains(output, "53 69") {
			t.Errorf("output %q shows the bytes of the secret", output)
		}
		if !strings.Contains(output, "token") {
			t.Errorf("output %q does not name the secret", output)
		}
	}
}
