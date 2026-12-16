package secrets

import (
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/cli/clitest"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestKeygen_Color(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name  string
		color string
		want  int
	}{
		// The color passes, and then git fails: there is no repository.
		{"lowercase letters, digits and dashes", "dark-red2", shell.ExitFailure},
		{"uppercase", "Blue", shell.ExitUsage},
		{"a space", "a b", shell.ExitUsage},
		{"a path", "a/b", shell.ExitUsage},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			_, fake := shelltest.New(t)
			fake.Answer("git", shelltest.Fail(exitGitFatal, "not a git repository"))
			if status, _, _ := clitest.Run(t, New(), fake, "keygen", tt.color); status != tt.want {
				t.Errorf("exit status %d, want %d", status, tt.want)
			}
		})
	}
}

func ageEncryptCalls(fake *shelltest.Fake) []shelltest.Call {
	return lo.Filter(fake.Calls("age"), func(call shelltest.Call, _ int) bool {
		return call.Argv[1] == "-e"
	})
}

func TestEncrypt(t *testing.T) {
	repo, fake := newFixture(t, "token", "unchanged")
	writeFile(t, filepath.Join(repo.secretsDir, "token"), "hunter2\n")
	writeFile(t, filepath.Join(repo.secretsDir, "unchanged.age"), openableHeader+"\nsame\n")
	writeFile(t, filepath.Join(repo.secretsDir, "unchanged"), "same\n")

	status, _, stderr := clitest.Run(t, New(), fake, "encrypt", "-y")

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	calls := ageEncryptCalls(fake)
	if len(calls) != 1 {
		t.Fatalf("age encrypted %d times, want once: %+v", len(calls), calls)
	}
	if got := strings.Join(
		calls[0].Argv[1:],
		" ",
	); got != "-e -r age1pq1recipient -a -o token.age" {
		t.Errorf("age arguments = %q", got)
	}
	if calls[0].Stdin != "hunter2\n" || calls[0].Dir != repo.secretsDir {
		t.Errorf("age call = %+v, want the plaintext on stdin, run in secrets/", calls[0])
	}
	if got, err := os.ReadFile(filepath.Join(repo.secretsDir, "token.age")); err != nil ||
		string(got) != openableHeader+"\nhunter2\n" {
		t.Errorf("token.age = %q, %v", got, err)
	}
}

func TestDecrypt(t *testing.T) {
	repo, fake := newFixture(t, "sub/token")
	writeFile(t, filepath.Join(repo.secretsDir, "sub", "token.age"), openableHeader+"\nhunter2\n")

	status, _, stderr := clitest.Run(t, New(), fake, "decrypt", "-y")

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	content, mode := readTestFile(t, filepath.Join(repo.secretsDir, "sub", "token"))
	if content != "hunter2\n" || mode != privateFileMode {
		t.Errorf("plaintext = %q (%v), want the text with mode %v", content, mode, privateFileMode)
	}
}

func TestDecrypt_OverwritesAnOpenFileWithAPrivateMode(t *testing.T) {
	repo, fake := newFixture(t, "token")
	writeFile(t, filepath.Join(repo.secretsDir, "token.age"), openableHeader+"\nnew\n")
	plaintext := filepath.Join(repo.secretsDir, "token")
	writeFile(t, plaintext, "")
	// the mode that git gives the placeholder
	if err := os.Chmod(plaintext, publicFileMode); err != nil {
		t.Fatal(err)
	}

	if status, _, stderr := clitest.Run(
		t,
		New(),
		fake,
		"decrypt",
		"-y",
	); status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}

	if content, mode := readTestFile(t, plaintext); content != "new\n" || mode != privateFileMode {
		t.Errorf("plaintext = %q (%v), want the text with mode %v", content, mode, privateFileMode)
	}
}

func TestRunApply_NothingPending(t *testing.T) {
	repo, fake := newFixture(t, "same")
	writeFile(t, filepath.Join(repo.secretsDir, "same.age"), openableHeader+"\nx\n")
	writeFile(t, filepath.Join(repo.secretsDir, "same"), "x\n")

	status, _, stderr := clitest.Run(t, New(), fake, "encrypt", "-y")

	if status != shell.ExitSuccess || len(ageEncryptCalls(fake)) != 0 ||
		!strings.Contains(stderr, "up to date") {
		t.Errorf("exit status %d, encryptions %d, stderr:\n%s",
			status, len(ageEncryptCalls(fake)), stderr)
	}
}

func TestRunApply_NothingPendingWithALockedSecret(t *testing.T) {
	repo, fake := newFixture(t, "locked")
	writeFile(t, filepath.Join(repo.secretsDir, "locked.age"), foreignKeyHeader+"\ndata")

	status, _, stderr := clitest.Run(t, New(), fake, "encrypt", "-y")

	if status != shell.ExitSuccess || strings.Contains(stderr, "up to date") ||
		!strings.Contains(
			stderr,
			"some secrets were not checked",
		) || !strings.Contains(stderr, "count=1") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
}

func TestRunApply_DryRun(t *testing.T) {
	repo, fake := newDryRunFixture(t, "token")
	writeFile(t, filepath.Join(repo.secretsDir, "token"), "hunter2\n")

	status, _, _ := clitest.Run(t, New(), fake, "-n", "encrypt", "-y")

	if status != shell.ExitSuccess || len(ageEncryptCalls(fake)) != 0 {
		t.Errorf("exit status %d, encryptions %d", status, len(ageEncryptCalls(fake)))
	}
	want := "age -e -r age1pq1recipient -a -o token.age < token"
	if skipped := fake.Skipped(); !slices.Contains(skipped, want) {
		t.Errorf("skipped = %q, want the command %q", skipped, want)
	}
}

func TestRunApply_TwoNamesForOneSecret(t *testing.T) {
	repo, fake := newFixture(t, "token")
	writeFile(t, filepath.Join(repo.secretsDir, "token"), "hunter2\n")

	status, _, stderr := clitest.Run(t, New(), fake, "encrypt", "-y", "token", "token.age")

	if status != shell.ExitSuccess || len(ageEncryptCalls(fake)) != 1 {
		t.Errorf("exit status %d, encryptions %d, stderr:\n%s",
			status, len(ageEncryptCalls(fake)), stderr)
	}
}

func TestRunApply_HardensExposedFiles(t *testing.T) {
	tests := []struct {
		name     string
		args     []string
		isDryRun bool
		wantMode os.FileMode
		// In the log, or in the dry-run output.
		wantSaid string
	}{
		{
			name:     "files become private",
			args:     []string{"encrypt", "-y"},
			wantMode: privateFileMode,
			wantSaid: "made 2 files private",
		},
		{
			name:     "a dry run changes nothing",
			args:     []string{"-n", "encrypt", "-y"},
			isDryRun: true,
			wantMode: publicFileMode,
			wantSaid: "make 2 files private",
		},
		{
			name:     "diff warns and changes nothing",
			args:     []string{"diff"},
			wantMode: publicFileMode,
			wantSaid: "other users can read files",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			newRepo := newFixture
			if tt.isDryRun {
				newRepo = newDryRunFixture
			}
			repo, fake := newRepo(t, "token")
			key := filepath.Join(repo.secretsDir, "keys", "test.key")
			plaintext := filepath.Join(repo.secretsDir, "token")
			writeFile(t, plaintext, "hunter2\n")
			for _, path := range []string{key, plaintext} {
				if err := os.Chmod(path, publicFileMode); err != nil {
					t.Fatal(err)
				}
			}

			if status, _, stderr := clitest.Run(
				t,
				New(),
				fake,
				tt.args...,
			); status != shell.ExitSuccess {
				t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
			}

			if !slices.Contains(slices.Concat(fake.Messages(), fake.Skipped()), tt.wantSaid) {
				t.Errorf("messages = %q, want %q", fake.Messages(), tt.wantSaid)
			}
			for _, path := range []string{key, plaintext} {
				if _, mode := readTestFile(t, path); mode != tt.wantMode {
					t.Errorf("%s has mode %v, want %v", filepath.Base(path), mode, tt.wantMode)
				}
			}
		})
	}
}

func TestRunApply_WarnsAboutOpenPlaintextInEveryState(t *testing.T) {
	repo, fake := newFixture(t, "synced", "locked")
	repo.write(t, "synced.age", openableHeader+"\nsecret\n")
	repo.write(t, "synced", "secret\n")
	repo.write(t, "locked.age", foreignKeyHeader+"\ndata")
	repo.write(t, "locked", "other\n")
	for _, name := range []string{"synced", "locked"} {
		if err := os.Chmod(filepath.Join(repo.secretsDir, name), publicFileMode); err != nil {
			t.Fatal(err)
		}
	}

	if status, _, stderr := clitest.Run(t, New(), fake, "diff"); status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}

	warning := strings.Join(fake.Messages(), "\n") + strings.Join(fake.Logs(), "\n")
	for _, name := range []string{"synced", "locked"} {
		if !strings.Contains(warning, name) ||
			!strings.Contains(warning, "other users can read files") {
			t.Errorf("no warning for %s in %q", name, warning)
		}
	}
}

func TestDiff(t *testing.T) {
	tests := []struct {
		name         string
		args         []string
		wantTextLast bool
	}{
		{"diff: the decrypted text is the old side", []string{"diff"}, false},
		{"decrypt: the file is the old side", []string{"decrypt", "-y"}, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			repo, fake := newFixture(t, "token")
			repo.write(t, "token", "new\n")
			repo.write(t, "token.age", openableHeader+"\nold\n")

			status, stdout, stderr := clitest.RunInTerminal(t, New(), fake, tt.args...)

			if status != shell.ExitSuccess {
				t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
			}
			if !strings.Contains(stdout, "the diff") {
				t.Errorf("stdout = %q, want the diff", stdout)
			}
			diffs := lo.Filter(fake.Calls("git"), func(call shelltest.Call, _ int) bool {
				return call.Argv[1] == "diff"
			})
			if len(diffs) != 1 || diffs[0].Stdin != "old\n" ||
				(diffs[0].Argv[len(diffs[0].Argv)-1] == "-") != tt.wantTextLast {
				t.Errorf("git diff calls = %+v", diffs)
			}
		})
	}
}

func TestDiff_Paging(t *testing.T) {
	const pager = "less -FRX"
	tests := []struct {
		name      string
		args      []string
		inTerm    bool
		wantPaged bool
	}{
		{"a terminal pages the diff", []string{"diff"}, true, true},
		{"a pipe gets the diff directly", []string{"diff"}, false, false},
		{"a dry run gets the diff directly", []string{"-n", "diff"}, true, false},
		{"an unattended encrypt gets the diff directly", []string{"encrypt", "-y"}, true, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			newRepo := newFixture
			if slices.Contains(tt.args, "-n") {
				newRepo = newDryRunFixture
			}
			repo, fake := newRepo(t, "token")
			repo.write(t, "token", "new\n")
			repo.write(t, "token.age", openableHeader+"\nold\n")
			base := fakeGit(filepath.Dir(repo.secretsDir))
			fake.Answer("git", func(call shelltest.Call) shelltest.Reply {
				if len(call.Argv) > 1 && call.Argv[1] == "var" {
					return shelltest.Reply{Stdout: pager + "\n"}
				}
				return base(call)
			})
			fake.Answer("sh", shelltest.Succeed(""))
			run := clitest.Run
			if tt.inTerm {
				run = clitest.RunInTerminal
			}

			status, stdout, stderr := run(t, New(), fake, tt.args...)

			if status != shell.ExitSuccess {
				t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
			}
			pagers := fake.Calls("sh")
			if !tt.wantPaged {
				if len(pagers) != 0 || !strings.Contains(stdout, "the diff") {
					t.Errorf("pager calls = %+v, stdout = %q, want the diff on stdout",
						pagers, stdout)
				}
				return
			}
			if len(pagers) != 1 || !slices.Equal(pagers[0].Argv, []string{"sh", "-c", pager}) {
				t.Fatalf("pager calls = %+v, want one run of %q", pagers, pager)
			}
			if !strings.Contains(pagers[0].Stdin, "the diff") {
				t.Errorf("pager input = %q, want the diff", pagers[0].Stdin)
			}
			if !slices.Contains(pagers[0].Env, "LESSSECURE=1") ||
				!slices.Contains(pagers[0].Env, "LESSHISTFILE=-") {
				t.Errorf("pager env = %q, want LESSSECURE and LESSHISTFILE", pagers[0].Env)
			}
			if strings.Contains(stdout, "the diff") ||
				strings.Contains(strings.Join(fake.Logs(), "\n"), "the diff") {
				t.Errorf("the diff reached stdout or the log")
			}
		})
	}
}

func TestDiff_PagerFailureKeepsTheDiff(t *testing.T) {
	repo, fake := newFixture(t, "token")
	repo.write(t, "token", "new\n")
	repo.write(t, "token.age", openableHeader+"\nold\n")
	base := fakeGit(filepath.Dir(repo.secretsDir))
	fake.Answer("git", func(call shelltest.Call) shelltest.Reply {
		if len(call.Argv) > 1 && call.Argv[1] == "var" {
			return shelltest.Reply{Stdout: "less\n"}
		}
		return base(call)
	})
	fake.Answer("sh", shelltest.Fail(shell.ExitNotFound, "sh: less: not found"))

	status, stdout, stderr := clitest.RunInTerminal(t, New(), fake, "diff")

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	if !strings.Contains(stdout, "the diff") {
		t.Errorf("stdout = %q, want the diff after the pager failed", stdout)
	}
	if !slices.ContainsFunc(fake.Messages(), func(message string) bool {
		return strings.Contains(message, "the pager failed")
	}) {
		t.Errorf("messages = %q, want a warning about the pager", fake.Messages())
	}
}

func TestRunApply_KeepsTheDiffOffAFile(t *testing.T) {
	tests := []struct {
		name     string
		args     []string
		wantDiff bool
	}{
		{"encrypt prints no diff", []string{"encrypt", "-y"}, false},
		{"decrypt prints no diff", []string{"decrypt", "-y"}, false},
		{"diff prints the diff", []string{"diff"}, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			repo, fake := newFixture(t, "token")
			repo.write(t, "token", "new\n")
			repo.write(t, "token.age", openableHeader+"\nold\n")

			status, stdout, stderr := clitest.Run(t, New(), fake, tt.args...)

			if status != shell.ExitSuccess {
				t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
			}
			if got := strings.Contains(stdout, "the diff"); got != tt.wantDiff {
				t.Errorf("diff printed = %t, want %t:\n%s", got, tt.wantDiff, stdout)
			}
			if hasHint := slices.Contains(
				fake.Messages(),
				`run "secrets diff" to see the changes`,
			); hasHint == tt.wantDiff {
				t.Errorf("hint logged = %t, want %t", hasHint, !tt.wantDiff)
			}
		})
	}
}

func TestRunApply_PrintsThePlanAndTheResult(t *testing.T) {
	repo, fake := newFixture(t, "token")
	repo.write(t, "token", "hunter2\n")

	status, stdout, stderr := clitest.Run(t, New(), fake, "encrypt", "-y")

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	for _, want := range []string{"ACTION", "new", "token", "encrypted"} {
		if !strings.Contains(stdout, want) {
			t.Errorf("stdout lacks %q:\n%s", want, stdout)
		}
	}
	if strings.Contains(stderr, "hunter2") || strings.Contains(stdout, "hunter2") {
		t.Error("the plaintext is in the output")
	}
}

func TestRunApply_RefusedConfirmation(t *testing.T) {
	clitest.WithoutTerminal(t)
	repo, fake := newFixture(t, "token")
	writeFile(t, filepath.Join(repo.secretsDir, "token.age"), openableHeader+"\nnew\n")
	repo.write(t, "token", "local edit\n")

	status, _, stderr := clitest.Run(t, New(), fake, "decrypt")

	if status != shell.ExitFailure || !strings.Contains(stderr, "stdin is not a terminal") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
	if content, _ := readTestFile(
		t,
		filepath.Join(repo.secretsDir, "token"),
	); content != "local edit\n" {
		t.Errorf("token = %q, the local edit is lost before the user agreed", content)
	}
}

func TestRunApply_RefusedConfirmation_Encrypt(t *testing.T) {
	clitest.WithoutTerminal(t)
	repo, fake := newFixture(t, "token")
	repo.write(t, "token", "hunter2\n")

	status, _, stderr := clitest.Run(t, New(), fake, "encrypt")

	if status != shell.ExitFailure || !strings.Contains(stderr, "stdin is not a terminal") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
	if len(ageEncryptCalls(fake)) != 0 {
		t.Error("it encrypted before the user agreed")
	}
	if _, err := os.Stat(filepath.Join(repo.secretsDir, "token.age")); err == nil {
		t.Error("token.age exists")
	}
}

func TestNew_NoPrivateKeys(t *testing.T) {
	repo, fake := newFixture(t, "token")
	// The placeholder that git keeps.
	repo.write(t, "keys/test.key", "")

	status, _, stderr := clitest.Run(t, New(), fake, "diff")

	if status != shell.ExitFailure || !strings.Contains(stderr, "no private keys") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
}

func TestRunApply_UnmanagedSecret(t *testing.T) {
	_, fake := newFixture(t, "token")

	status, _, stderr := clitest.Run(t, New(), fake, "diff", "nope")

	if status != shell.ExitUsage ||
		!strings.Contains(strings.ToLower(stderr), "not a managed secret: nope") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
}

func TestNew_KeepsPlaintextInsideSecretsDir(t *testing.T) {
	const marker = "SECRET-MARKER-0451"
	tests := []struct {
		name  string
		args  []string
		files map[string]string
	}{
		{"encrypt", []string{"encrypt", "-y"}, map[string]string{"token": marker + "\n"}},
		{
			"decrypt",
			[]string{"decrypt", "-y"},
			map[string]string{"token.age": openableHeader + "\n" + marker + "\n"},
		},
		{"diff", []string{"diff"}, map[string]string{
			"token":     marker + " new\n",
			"token.age": openableHeader + "\n" + marker + " old\n",
		}},
		{"keygen", []string{"keygen", "blue"}, nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// A command that writes a temporary file fails here.
			t.Setenv("TMPDIR", filepath.Join(t.TempDir(), "absent"))
			repo, fake := newFixture(t, "token")
			for name, content := range tt.files {
				repo.write(t, name, content)
			}
			fake.Answer("age-keygen", func(call shelltest.Call) shelltest.Reply {
				if len(call.Argv) > 1 && call.Argv[1] == "-y" {
					return shelltest.Reply{Stdout: "age1pq1public\n"}
				}
				return shelltest.Reply{Stdout: "AGE-SECRET-KEY-PQ-1" + marker + "\n"}
			})

			status, stdout, stderr := clitest.RunInTerminal(
				t, New(), fake, slices.Concat([]string{"-vv"}, tt.args)...,
			)

			if status != shell.ExitSuccess {
				t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
			}
			everyOutput := slices.Concat(fake.Logs(), fake.Commands(), []string{stderr, stdout})
			for _, text := range everyOutput {
				if strings.Contains(text, marker) {
					t.Errorf("the secret is in the output: %q", text)
				}
			}
		})
	}
}

func TestNew_Help(t *testing.T) {
	clitest.CheckHelp(t, New, "decrypt", "diff", "encrypt", "keygen")
}

func TestRunApply_DecryptAsksOnlyBeforeOverwriting(t *testing.T) {
	tests := []struct {
		name      string
		plaintext string
		wantAsked bool
	}{
		{"filling an empty file needs no answer", "", false},
		{"replacing local edits needs an answer", "edited\n", true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			clitest.WithoutTerminal(t)
			repo, fake := newFixture(t, "token")
			repo.write(t, "token", tt.plaintext)
			repo.write(t, "token.age", openableHeader+"\nsaved\n")

			status, _, stderr := clitest.Run(t, New(), fake, "decrypt")

			isAsked := strings.Contains(stderr, "stdin is not a terminal")
			if isAsked != tt.wantAsked || (status != shell.ExitSuccess) != tt.wantAsked {
				t.Errorf("exit status %d, asked = %t, want asked = %t:\n%s",
					status, isAsked, tt.wantAsked, stderr)
			}
		})
	}
}

func TestRunApply_DryRunDecryptShowsTheAgeCommand(t *testing.T) {
	repo, fake := newDryRunFixture(t, "token")
	repo.write(t, "token.age", openableHeader+"\nsaved\n")

	status, _, stderr := clitest.Run(t, New(), fake, "-n", "decrypt")

	want := "write secrets/token"
	if status != shell.ExitSuccess || !slices.Contains(fake.Skipped(), want) {
		t.Fatalf("exit status %d, skipped = %q, want %q:\n%s", status, fake.Skipped(), want, stderr)
	}
	if !strings.Contains(stderr, "age -d -i keys/test.key -o token -- token.age") {
		t.Errorf("the log lacks the age command:\n%s", stderr)
	}
}
