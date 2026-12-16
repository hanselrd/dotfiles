package update

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	privateFileMode = 0o600

	// git grep exits with 1 when nothing matches. Any other code is an error.
	exitGitError = 2
)

func pinRepo(t *testing.T, isDryRun bool, nixText string, commitsByRepo map[string]string) (
	*shell.Shell, *shelltest.Fake, string,
) {
	t.Helper()
	dir := t.TempDir()
	t.Chdir(dir)
	nixFile := filepath.Join(dir, "pins.nix")
	writeFile(t, nixFile, nixText)

	newShell := shelltest.New
	if isDryRun {
		newShell = shelltest.NewDryRun
	}
	sh, fake := newShell(t)
	fake.Answer("git", func(call shelltest.Call) shelltest.Reply {
		switch call.Argv[1] {
		case "grep":
			var lines strings.Builder
			for i, line := range strings.Split(strings.TrimSuffix(nixText, "\n"), "\n") {
				fmt.Fprintf(&lines, "pins.nix:%d:%s\n", i+1, line)
			}
			return shelltest.Reply{Stdout: lines.String()}
		case "ls-remote":
			for repo, commit := range commitsByRepo {
				if strings.Contains(call.Argv[3], "/"+repo+".git") {
					return shelltest.Reply{Stdout: commit + "\t" + refName(call.Argv[4]) + "\n"}
				}
			}
			// Like git, a remote without the ref prints nothing.
			return shelltest.Reply{}
		}
		return shelltest.Reply{ExitCode: shell.ExitFailure}
	})
	return sh, fake, nixFile
}

// A name that starts with v is an annotated tag with a peeled entry. Any other name is a branch.
func refName(request string) string {
	if strings.HasPrefix(request, "v") {
		return "refs/tags/" + request + "^{}"
	}
	return "refs/heads/" + request
}

func writeFile(t *testing.T, path, text string) {
	t.Helper()
	if err := os.WriteFile(path, []byte(text), privateFileMode); err != nil {
		t.Fatal(err)
	}
}

func fetchTreeLog(specifiedEscaped, expected, got string) string {
	return fmt.Sprintf(
		"error: NAR hash mismatch in input 'github:o/r/abc?narHash=%s', expected '%s' but got '%s'\n",
		specifiedEscaped,
		expected,
		got,
	)
}

func nixBuild(sh *shell.Shell) *shell.Command { return sh.Command("nix", "build", "x") }
