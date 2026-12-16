package eject

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/cli/clitest"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestRequireHomeConfig(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		homeConfig string
		wantErr    error
	}{
		{"a configuration of the flake", "me@box", nil},
		{"one the flake does not have", "nobody@box", errUnknownHomeConfig},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.NewDryRun(t)
			fake.Answer("nix", shelltest.Succeed(`["me@box","you@box"]`))

			err := requireHomeConfig(t.Context(), sh, tt.homeConfig)

			if !errors.Is(err, tt.wantErr) {
				t.Errorf("err = %v, want %v", err, tt.wantErr)
			}
		})
	}
}

func TestResolvePrefix(t *testing.T) {
	t.Parallel()
	if got := resolvePrefix("", "/home/me", "abc123"); got != "/home/me/.nix/_/abc123" {
		t.Errorf("default prefix = %s", got)
	}
	if got := resolvePrefix("/opt/x", "/home/me", "abc123"); got != "/opt/x" {
		t.Errorf("explicit prefix = %s", got)
	}
}

const homeStorePath = "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-home"

func fakeHome(t *testing.T, isDryRun bool) *shelltest.Fake {
	t.Helper()
	home := t.TempDir()
	if err := os.Mkdir(filepath.Join(home, "profile"), privateDirMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(
		filepath.Join(home, "profile"),
		filepath.Join(home, ".nix-profile"),
	); err != nil {
		t.Fatal(err)
	}
	t.Setenv("HOME", home)

	newShell := shelltest.New
	if isDryRun {
		newShell = shelltest.NewDryRun
	}
	_, fake := newShell(t)
	fake.Answer("git", shelltest.Succeed("abc123\n"))
	fake.Answer("nix", func(call shelltest.Call) shelltest.Reply {
		if call.Argv[1] == "eval" {
			return shelltest.Reply{Stdout: `["me@box"]`}
		}
		return shelltest.Reply{Stdout: homeStorePath + "\n"}
	})
	fake.Answer("nix-store", shelltest.Succeed(homeStorePath+"\n"))
	return fake
}

func TestRun_DryRun(t *testing.T) {
	fake := fakeHome(t, true)

	status, _, stderr := clitest.Run(
		t,
		New(),
		fake,
		"-n",
		"-o",
		"/opt/nix/_/pinned",
		"me@box",
	)

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	for _, program := range []string{"tar", "grep", "sed", "zstd", "cp", "ln"} {
		if calls := fake.Calls(program); len(calls) != 0 {
			t.Errorf("a dry run started %s: %+v", program, calls)
		}
	}
	skipped := strings.Join(fake.Skipped(), "\n")
	wantSteps := []string{
		"copy 1 store paths", "rewrite /nix/store references", "tar -cPf", "cp -a", "ln -snf --",
	}
	for _, step := range wantSteps {
		if !strings.Contains(skipped, step) {
			t.Errorf("the plan lacks %q:\n%s", step, skipped)
		}
	}
}

func TestRun_UnknownHomeConfig(t *testing.T) {
	fake := fakeHome(t, false)

	status, _, stderr := clitest.Run(t, New(), fake, "-o", "/opt/nix/_/pinned", "nobody@box")

	if status != shell.ExitUsage ||
		!strings.Contains(strings.ToLower(stderr), "unknown home configuration: nobody@box") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
	if slices.ContainsFunc(
		fake.Commands(),
		func(c string) bool { return strings.HasPrefix(c, "nix build") },
	) {
		t.Error("it built something before checking the name")
	}
}

func TestRun_BadOutputPrefix(t *testing.T) {
	fake := fakeHome(t, true)

	status, _, stderr := clitest.Run(t, New(), fake, "-o", "relative", "me@box")

	if status != shell.ExitUsage ||
		!strings.Contains(strings.ToLower(stderr), "--output must be an absolute path: relative") {
		t.Errorf("exit status %d, want %d (usage). stderr:\n%s", status, shell.ExitUsage, stderr)
	}
}

func TestRun_AsksBeforeItChangesFiles(t *testing.T) {
	clitest.WithoutTerminal(t)
	fake := fakeHome(t, false)

	status, _, stderr := clitest.Run(t, New(), fake, "-o", "/opt/nix/_/pinned", "me@box")

	if status != shell.ExitFailure || !strings.Contains(stderr, "stdin is not a terminal") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
	for _, program := range []string{"cp", "tar", "grep", "sed", "zstd", "ln"} {
		if calls := fake.Calls(program); len(calls) != 0 {
			t.Errorf("%s ran before the user agreed: %+v", program, calls)
		}
	}
}

func TestRun_ArchiveFileError(t *testing.T) {
	t.Setenv("TMPDIR", filepath.Join(t.TempDir(), "absent"))
	fake := fakeHome(t, false)
	fake.Answer("cp", shelltest.Succeed(""))
	fake.Answer("grep", shelltest.Succeed(""))
	fake.Answer("tar", shelltest.Succeed(""))
	fake.Answer("sed", shelltest.Succeed(""))
	fake.Answer("zstd", shelltest.Succeed(""))
	fake.Answer("ln", shelltest.Succeed(""))

	status, _, stderr := clitest.Run(t, New(), fake, "-y", "-o", "/opt/nix/_/pinned", "me@box")

	if status != shell.ExitFailure || strings.Count(stderr, "creating the archive file") != 1 {
		t.Errorf("exit status %d, want %d with the step named once. stderr:\n%s",
			status, shell.ExitFailure, stderr)
	}
}

func TestRun_RemovesIncompleteArchive(t *testing.T) {
	tmp := t.TempDir()
	t.Setenv("TMPDIR", tmp)
	fake := fakeHome(t, false)
	for _, program := range []string{"cp", "grep", "tar", "sed", "ln"} {
		fake.Answer(program, shelltest.Succeed(""))
	}
	fake.Answer("zstd", shelltest.Fail(shell.ExitFailure, "no space left"))

	status, _, stderr := clitest.Run(t, New(), fake, "-y", "-o", "/opt/nix/_/pinned", "me@box")

	if status != shell.ExitFailure {
		t.Fatalf("exit status %d, stderr:\n%s", status, stderr)
	}
	if left, _ := filepath.Glob(filepath.Join(tmp, "eject-deps-*")); len(left) != 0 {
		t.Errorf("the incomplete archive stays: %q", left)
	}
}

func TestNew_Help(t *testing.T) {
	clitest.CheckHelp(t, New)
}
