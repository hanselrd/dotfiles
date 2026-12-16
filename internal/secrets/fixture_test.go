package secrets

import (
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const testPublicRecipient = "age1pq1recipient"

type fixture struct {
	secretsDir string
	workspace  workspace
}

func newRules(managed []string) map[string]rule {
	return lo.SliceToMap(managed, func(name string) (string, rule) {
		return name, rule{publicKeys: []string{testPublicRecipient}, isArmored: true}
	})
}

// newWorkspaceFixture does not change the working directory, so tests can run in parallel.
func newWorkspaceFixture(t *testing.T, managed ...string) fixture {
	t.Helper()
	root, secretsDir := openTestRoot(t)
	return fixture{secretsDir, workspace{
		secretsDir:  secretsDir,
		root:        root,
		workingDir:  secretsDir,
		rules:       newRules(managed),
		privateKeys: []string{"keys/test.key"},
	}}
}

func (f fixture) write(t *testing.T, name, content string) {
	t.Helper()
	writeFile(t, filepath.Join(f.secretsDir, name), content)
}

func writeFile(t *testing.T, path, content string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), privateDirMode); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(content), privateFileMode); err != nil {
		t.Fatal(err)
	}
}

const (
	openableHeader = "openable"
	// The fake age treats a file with any other first line as corrupt.
	foreignKeyHeader = "someone else's key"

	ageReport = "age: " + ageBugReportLine + " at https://filippo.io/age/report"
)

const (
	readOnlyDirMode    os.FileMode = 0o500
	privateDirMode     os.FileMode = 0o750
	ownerDirMode       os.FileMode = 0o700
	executableFileMode os.FileMode = 0o755
)

const (
	exitAgeFailure = shell.ExitFailure
	exitAgeUsage   = shell.ExitUsage
	exitGitFatal   = 128
)

func fakeAge(call shelltest.Call) shelltest.Reply {
	if len(call.Argv) < 2 {
		return shelltest.Reply{ExitCode: exitAgeUsage}
	}
	switch call.Argv[1] {
	case "-d":
		data, err := os.ReadFile(filepath.Join(call.Dir, call.Argv[len(call.Argv)-1]))
		first, rest, _ := strings.Cut(string(data), "\n")
		switch {
		case err == nil && first == openableHeader:
			return shelltest.Reply{Stdout: rest}
		case err == nil && first == foreignKeyHeader:
			return shelltest.Reply{
				ExitCode: exitAgeFailure,
				Stderr:   ageErrorPrefix + ageNoMatchingKeyError + "\n" + ageReport,
			}
		}
		return shelltest.Reply{
			ExitCode: exitAgeFailure,
			Stderr:   ageErrorPrefix + "failed to read header: unexpected EOF\n" + ageReport,
		}
	case "-e":
		index := slices.Index(call.Argv, "-o")
		if index < 0 || index+1 >= len(call.Argv) {
			return shelltest.Reply{ExitCode: exitAgeUsage, Stderr: "no output file"}
		}
		target := filepath.Join(call.Dir, call.Argv[index+1])
		if err := os.WriteFile(
			target,
			[]byte(openableHeader+"\n"+call.Stdin),
			publicFileMode,
		); err != nil {
			return shelltest.Reply{ExitCode: exitAgeFailure, Stderr: err.Error()}
		}
		return shelltest.Reply{}
	}
	return shelltest.Reply{ExitCode: exitAgeUsage}
}

func fakeGit(root string) shelltest.Handler {
	return func(call shelltest.Call) shelltest.Reply {
		switch {
		case len(call.Argv) > 1 && call.Argv[1] == "diff":
			return shelltest.Reply{Stdout: "the diff\n", ExitCode: git.ExitDiffDiffers}
		case len(call.Argv) > 1 && call.Argv[1] == "config":
			return shelltest.Reply{ExitCode: git.ExitConfigUnset}
		case len(call.Argv) > 1 && call.Argv[1] == "var":
			return shelltest.Reply{}
		}
		return shelltest.Reply{Stdout: root + "\n"}
	}
}

func rulesJSON(managed []string) string {
	entries := lo.Map(managed, func(name string, _ int) string {
		return fmt.Sprintf(
			`%q:{"publicKeys":[%q],"armor":true}`, name+".age", testPublicRecipient,
		)
	})
	return "{" + strings.Join(entries, ",") + "}"
}

// newFixture changes the working directory, so the test cannot run in parallel.
func newFixture(t *testing.T, managed ...string) (fixture, *shelltest.Fake) {
	t.Helper()
	return makeFixture(t, false, managed)
}

func newDryRunFixture(t *testing.T, managed ...string) (fixture, *shelltest.Fake) {
	t.Helper()
	return makeFixture(t, true, managed)
}

func makeFixture(t *testing.T, isDryRun bool, managed []string) (fixture, *shelltest.Fake) {
	t.Helper()
	root := t.TempDir()
	secretsDir := filepath.Join(root, "secrets")
	writeFile(t, filepath.Join(secretsDir, "keys", "test.key"), "AGE-SECRET-KEY-PQ-1TEST\n")
	t.Chdir(secretsDir)

	newShell := shelltest.New
	if isDryRun {
		newShell = shelltest.NewDryRun
	}
	_, fake := newShell(t)
	fake.Answer("git", fakeGit(root))
	fake.Answer("nix", shelltest.Succeed(rulesJSON(managed)))
	fake.Answer("age", fakeAge)
	return fixture{secretsDir: secretsDir}, fake
}

func openTestRoot(t *testing.T) (*os.Root, string) {
	t.Helper()
	dir := t.TempDir()
	root, err := os.OpenRoot(dir)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = root.Close() })
	return root, dir
}
