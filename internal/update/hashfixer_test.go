package update

import (
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestHashFixer_BuildFixingHashes(t *testing.T) {
	mismatch := func(status int) shelltest.Handler {
		return func(shelltest.Call) shelltest.Reply {
			return shelltest.Reply{
				Stderr:   "specified: sha256-OLD\n     got:    sha256-NEW\n",
				ExitCode: status,
			}
		}
	}
	tests := []struct {
		name       string
		build      shelltest.Handler
		git        shelltest.Handler
		wantFile   string
		wantBuilds int
		wantErr    func(error) bool
	}{
		{
			"a mismatch with the failure status",
			shelltest.Sequence(mismatch(shell.ExitFailure), shelltest.Succeed("")),
			shelltest.Succeed("package.nix\n"),
			`vendorHash = "sha256-NEW";`,
			2,
			nil,
		},
		{
			"a mismatch with status 102",
			shelltest.Sequence(mismatch(nix.ExitHashMismatch), shelltest.Succeed("")),
			shelltest.Succeed("package.nix\n"),
			`vendorHash = "sha256-NEW";`,
			2,
			nil,
		},
		{
			"another failure",
			shelltest.Fail(shell.ExitFailure, "error: boom"),
			shelltest.Succeed("package.nix\n"),
			`vendorHash = "sha256-OLD";`,
			1,
			func(err error) bool {
				_, ok := errors.AsType[*shell.CommandError](err)
				return ok && strings.Contains(err.Error(), "boom")
			},
		},
		{
			"a hash that stays wrong",
			mismatch(shell.ExitFailure),
			shelltest.Fail(git.ExitGrepNoMatch, ""),
			`vendorHash = "sha256-OLD";`,
			2,
			func(err error) bool { return errors.Is(err, errHashStillWrong) },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			dir := t.TempDir()
			t.Chdir(dir)
			nixFile := filepath.Join(dir, "package.nix")
			writeFile(t, nixFile, `vendorHash = "sha256-OLD";`+"\n")
			sh, fake := shelltest.New(t)
			fake.Answer("nix", tt.build)
			fake.Answer("git", tt.git)

			err := newHashFixer(sh).buildFixingHashes(t.Context(), nixBuild(sh))

			if (tt.wantErr == nil) != (err == nil) || (tt.wantErr != nil && !tt.wantErr(err)) {
				t.Errorf("err = %v", err)
			}
			if got, _ := os.ReadFile(nixFile); string(got) != tt.wantFile+"\n" {
				t.Errorf("file = %q, want %q", got, tt.wantFile)
			}
			if builds := len(fake.Calls("nix")); builds != tt.wantBuilds {
				t.Errorf("nix ran %d times, want %d", builds, tt.wantBuilds)
			}
		})
	}
}

func TestFixHashes_EvalMismatch(t *testing.T) {
	dir := t.TempDir()
	t.Chdir(dir)
	nixFile := filepath.Join(dir, "pins.nix")
	writeFile(t, nixFile, `hash = "sha256-OLD=";`+"\n")
	sh, fake := shelltest.New(t)
	fake.Answer("nix", shelltest.Sequence(
		shelltest.Fail(
			shell.ExitFailure,
			fetchTreeLog("sha256-OLD%3D", "sha256-NEW=", "sha256-OLD="),
		),
		shelltest.Succeed(`{"homeConfigurations":["me@host"]}`),
		shelltest.Succeed(""),
	))
	fake.Answer("git", shelltest.Succeed("pins.nix\n"))

	if err := fixHashes(t.Context(), sh); err != nil {
		t.Fatal(err)
	}
	got, _ := os.ReadFile(nixFile)
	if string(got) != `hash = "sha256-NEW=";`+"\n" {
		t.Errorf("hash not replaced: %s", got)
	}
	if calls := len(fake.Calls("nix")); calls != 3 {
		t.Errorf("expected eval, eval, build: got %d nix calls", calls)
	}
}

func TestFixHashes_DryRunStopsAtStaleHash(t *testing.T) {
	dir := t.TempDir()
	t.Chdir(dir)
	nixFile := filepath.Join(dir, "pins.nix")
	writeFile(t, nixFile, `hash = "sha256-OLD=";`+"\n")
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer(
		"nix",
		shelltest.Fail(
			shell.ExitFailure,
			fetchTreeLog("sha256-OLD%3D", "sha256-NEW=", "sha256-OLD="),
		),
	)
	fake.Answer("git", shelltest.Succeed("pins.nix\n"))

	if err := fixHashes(t.Context(), sh); err != nil {
		t.Fatalf("a dry run must not fail on the hash that it did not fix: %v", err)
	}

	if got, _ := os.ReadFile(nixFile); string(got) != `hash = "sha256-OLD=";`+"\n" {
		t.Errorf("a dry run changed the file: %s", got)
	}
	if !slices.Contains(fake.Messages(), "hash would be fixed") {
		t.Errorf("messages = %q", fake.Messages())
	}
}

func TestHashFixer_LogsAfterTheEdit(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("nix", shelltest.Fail(shell.ExitFailure, "specified: sha256-A\n got: sha256-B\n"))
	fake.Answer(
		"git",
		shelltest.Fail(exitGitError, "fatal: broken"),
	)

	if err := newHashFixer(sh).buildFixingHashes(t.Context(), nixBuild(sh)); err == nil {
		t.Fatal("want an error")
	}

	if slices.Contains(fake.Messages(), "hash fixed") {
		t.Errorf("logged a fix that did not happen: %q", fake.Messages())
	}
}
