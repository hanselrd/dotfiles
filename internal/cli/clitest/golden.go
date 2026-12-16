package clitest

import (
	"flag"
	"os"
	"path/filepath"
	"testing"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	goldenDirMode  = 0o755
	goldenFileMode = 0o644
)

var shouldUpdateGolden = flag.Bool("update", false, "rewrite the golden files of the help tests")

// The test fails until a person runs it with -update and reviews the diff. newApp returns a
// new app for each run, because the flags that an app binds keep their values between runs.
func CheckHelp(t *testing.T, newApp func() *cli.App, subcommands ...string) {
	t.Helper()
	type helpCase struct {
		name string
		args []string
	}
	cases := []helpCase{{"root", []string{"--help"}}, {"version", []string{"--version"}}}
	for _, subcommand := range subcommands {
		cases = append(cases, helpCase{subcommand, []string{subcommand, "--help"}})
	}

	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			_, fake := shelltest.New(t)
			status, stdout, stderr := Run(t, newApp(), fake, c.args...)
			if status != shell.ExitSuccess {
				t.Fatalf("status = %d, stderr = %q", status, stderr)
			}
			checkGolden(t, filepath.Join("testdata", "help", c.name+".golden"), stdout+stderr)
		})
	}
}

func checkGolden(t *testing.T, path, got string) {
	t.Helper()
	if *shouldUpdateGolden {
		if err := os.MkdirAll(filepath.Dir(path), goldenDirMode); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(got), goldenFileMode); err != nil {
			t.Fatal(err)
		}
		return
	}
	want, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("reading the golden file: %v (run the test with -update)", err)
	}
	if got != string(want) {
		t.Errorf(
			"output differs from %s (run the test with -update to accept it)\ngot:\n%s\nwant:\n%s",
			path,
			got,
			want,
		)
	}
}
