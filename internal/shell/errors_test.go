package shell_test

import (
	"strconv"
	"strings"
	"syscall"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	extraArgCount   = 10
	hugeArgCount    = 1000
	maxMessageBytes = 200
)

func TestCommandError_Error(t *testing.T) {
	t.Parallel()
	manyArgs := []string{"sed"}
	for i := range extraArgCount {
		manyArgs = append(manyArgs, "f"+strconv.Itoa(i))
	}
	tests := []struct {
		name string
		err  shell.CommandError
		want string
	}{
		{
			"a status",
			shell.CommandError{Argv: []string{"tool", "a b"}, ExitCode: exitCustom},
			"tool 'a b' exited with status 3",
		},
		{
			"a signal",
			shell.CommandError{
				Argv:     []string{"tool"},
				ExitCode: shell.ExitSignalBase + int(syscall.SIGTERM),
				Signal:   syscall.SIGTERM,
			},
			"tool was killed by signal: terminated",
		},
		{
			"the end of a long stderr",
			shell.CommandError{
				Argv:     []string{"tool"},
				ExitCode: shell.ExitFailure,
				Stderr:   "1\n2\n3\n4\n5\n6\n7\n",
			},
			"tool exited with status 1: 3\n4\n5\n6\n7",
		},
		{
			"the start of a long command",
			shell.CommandError{Argv: manyArgs, ExitCode: shell.ExitFailure},
			"sed f0 f1 f2 f3 f4 f5 f6 … (+3 more) exited with status 1",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			argCount := len(tt.err.Argv)
			if got := tt.err.Error(); got != tt.want {
				t.Errorf("Error() = %q, want %q", got, tt.want)
			}
			if len(tt.err.Argv) != argCount {
				t.Error("Error must keep every argument")
			}
		})
	}
}

func TestCommandError_ErrorSize(t *testing.T) {
	t.Parallel()
	argv := make([]string, hugeArgCount)
	err := &shell.CommandError{Argv: argv, ExitCode: shell.ExitFailure}
	if got := err.Error(); len(got) > maxMessageBytes || strings.Count(got, "\n") > 0 {
		t.Errorf("message of %d bytes is too long", len(got))
	}
}
