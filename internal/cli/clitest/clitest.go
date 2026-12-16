package clitest

import (
	"bytes"
	"os"
	"testing"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func Run(
	tb testing.TB,
	app *cli.App,
	fake *shelltest.Fake,
	args ...string,
) (status int, stdout, stderr string) {
	tb.Helper()
	return run(tb, app, fake, args, fake.Option())
}

func RunInTerminal(
	tb testing.TB,
	app *cli.App,
	fake *shelltest.Fake,
	args ...string,
) (status int, stdout, stderr string) {
	tb.Helper()
	return run(tb, app, fake, args, fake.Option(), shell.WithTerminalOutput())
}

func run(
	tb testing.TB,
	app *cli.App,
	fake *shelltest.Fake,
	args []string,
	options ...shell.Option,
) (status int, stdout, stderr string) {
	tb.Helper()
	var out, errOut bytes.Buffer
	app.SetOutput(&out, &errOut)
	app.SetEnv(func(string) string { return "" })
	status = app.Run(tb.Context(), args, options...)
	return status, out.String(), errOut.String()
}

// os.Stdin becomes a pipe so that no code takes it for a terminal, also when a person runs
// the tests in one. The test must not run in parallel, because it changes a global.
func WithoutTerminal(t testing.TB) {
	t.Helper()
	reader, writer, err := os.Pipe()
	if err != nil {
		t.Fatal(err)
	}
	original := os.Stdin
	os.Stdin = reader
	t.Cleanup(func() {
		os.Stdin = original
		_ = reader.Close()
		_ = writer.Close()
	})
}
