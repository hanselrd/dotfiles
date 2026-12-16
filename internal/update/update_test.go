package update_test

import (
	"slices"
	"strings"
	"testing"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/cli/clitest"
	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
	"github.com/hanselrd/dotfiles/internal/update"
)

func TestRun_DryRun(t *testing.T) {
	t.Parallel()
	_, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed(
		`{"nixosConfigurations":["box"],"darwinConfigurations":["mac"],"homeConfigurations":["me@box"]}`,
	))

	status, _, _ := clitest.Run(t, update.New(), fake, "-n", "-G")

	if status != shell.ExitSuccess {
		t.Fatalf("exit status %d, want %d", status, shell.ExitSuccess)
	}
	builds := lo.Filter(fake.Skipped(), func(command string, _ int) bool {
		return strings.HasPrefix(command, "nix build")
	})
	want := []string{
		"nix build --impure --no-link --keep-going" +
			` '.#nixosConfigurations."box".config.system.build.toplevel'` +
			` '.#darwinConfigurations."mac".system'` +
			` '.#homeConfigurations."me@box".activationPackage'` +
			` '.#dotfiles-with-secrets'`,
	}
	if !slices.Equal(builds, want) {
		t.Errorf("builds =\n%q\nwant\n%q", builds, want)
	}
}

// Git shows and undoes the edits, so update needs no confirmation.
func TestRun_DoesNotAsk(t *testing.T) {
	clitest.WithoutTerminal(t)
	_, fake := shelltest.New(t)
	fake.Answer("git", shelltest.Fail(git.ExitGrepNoMatch, ""))

	status, _, stderr := clitest.Run(t, update.New(), fake, "-N")

	if status != shell.ExitSuccess || strings.Contains(stderr, "stdin is not a terminal") {
		t.Errorf("exit status %d, stderr:\n%s", status, stderr)
	}
}

func TestRun_SkipAll(t *testing.T) {
	t.Parallel()
	_, fake := shelltest.New(t)

	if status, _, _ := clitest.Run(t, update.New(), fake, "-G", "-N"); status != shell.ExitSuccess {
		t.Errorf("exit status %d, want %d", status, shell.ExitSuccess)
	}
	if commands := fake.Commands(); len(commands) != 0 {
		t.Errorf("ran %q", commands)
	}
}

func TestNew_Help(t *testing.T) {
	clitest.CheckHelp(t, update.New)
}
