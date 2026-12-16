package shell_test

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestCommand_String_Context(t *testing.T) {
	t.Parallel()
	workingDir, err := os.Getwd()
	if err != nil {
		t.Fatal(err)
	}
	tests := []struct {
		name    string
		command func(*shell.Shell) *shell.Command
		want    string
	}{
		{
			"a directory below the working directory is relative",
			func(sh *shell.Shell) *shell.Command {
				return sh.Command("age", "-d").Dir(filepath.Join(workingDir, "secrets"))
			},
			"(cd secrets && age -d)",
		},
		{
			"the working directory itself needs no cd",
			func(sh *shell.Shell) *shell.Command { return sh.Command("age").Dir(workingDir) },
			"age",
		},
		{
			"a directory elsewhere stays absolute",
			func(sh *shell.Shell) *shell.Command { return sh.Command("age").Dir("/elsewhere/dir") },
			"(cd /elsewhere/dir && age)",
		},
		{
			"the environment comes first and the value is quoted",
			func(sh *shell.Shell) *shell.Command {
				return sh.Command("sed", "-n").Env("LC_ALL=C", "NOTE=a b")
			},
			"LC_ALL=C NOTE='a b' sed -n",
		},
		{
			"input from a file reads the file",
			func(sh *shell.Shell) *shell.Command {
				return sh.Command("age", "-e").InputFrom("gh-token", "secret text").Sensitive()
			},
			"age -e < gh-token",
		},
		{
			"sensitive input is hidden",
			func(sh *shell.Shell) *shell.Command {
				return sh.Command("age", "-e").Input("secret text").Sensitive()
			},
			"age -e < (hidden)",
		},
		{
			"a short line becomes printf",
			func(sh *shell.Shell) *shell.Command { return sh.Command("tee").Input("300") },
			"printf '%s' 300 | tee",
		},
		{
			"a short line with a newline keeps the newline",
			func(sh *shell.Shell) *shell.Command { return sh.Command("tee").Input("a b\n") },
			`printf '%s\n' 'a b' | tee`,
		},
		{
			"many lines get a placeholder",
			func(sh *shell.Shell) *shell.Command { return sh.Command("sort").Input("b\na\n") },
			"sort < (2 lines, -vv shows them)",
		},
		{
			"empty input is /dev/null",
			func(sh *shell.Shell) *shell.Command { return sh.Command("cat").Input("") },
			"cat < /dev/null",
		},
		{
			"all parts together",
			func(sh *shell.Shell) *shell.Command {
				return sh.Command("tee").Env("A=1").Input("x").Dir("/elsewhere")
			},
			"(cd /elsewhere && printf '%s' x | A=1 tee)",
		},
	}
	sh, _ := shelltest.New(t)
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := tt.command(sh).String(); got != tt.want {
				t.Errorf("String() = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestCommand_Marker(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		arg  string
		want string
	}{
		{"a plain argument uses the sh marker", "a b", "$ tool 'a b'"},
		{"a tab needs bash", "a\tb", "bash$ tool $'a\\tb'"},
		{"an escape character needs bash", "\x1b[0m", "bash$ tool $'\\x1b[0m'"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("tool", shelltest.Succeed(""))
			if err := sh.Command("tool", tt.arg).Run(t.Context()); err != nil {
				t.Fatal(err)
			}
			if got := fake.Messages()[0]; got != tt.want {
				t.Errorf("first message = %q, want %q", got, tt.want)
			}
		})
	}

	t.Run("a dry run keeps the shell marker after its own", func(t *testing.T) {
		t.Parallel()
		sh, fake := shelltest.NewDryRun(t)
		if err := sh.Command("tool", "a\tb").Run(t.Context()); err != nil {
			t.Fatal(err)
		}
		if got := fake.Messages()[0]; !strings.HasPrefix(got, "~ (dry-run) bash$ tool") {
			t.Errorf("message = %q", got)
		}
	})
}
