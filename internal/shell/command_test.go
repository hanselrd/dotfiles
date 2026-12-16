package shell_test

import (
	"context"
	"errors"
	"log/slog"
	"os/exec"
	"slices"
	"strings"
	"testing"
	"unicode/utf8"

	"mvdan.cc/sh/v3/expand"
	"mvdan.cc/sh/v3/syntax"

	"github.com/hanselrd/dotfiles/internal/logging"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	exitCustom = 3
	exitOther  = 4
)

func TestCommand_Run(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name         string
		isDryRun     bool
		allowedCodes []int
		reply        shelltest.Handler
		wantRan      bool
		wantErr      bool
	}{
		{name: "runs and logs", reply: shelltest.Succeed(""), wantRan: true},
		{
			name:     "dry run does nothing",
			isDryRun: true,
			reply:    shelltest.Fail(shell.ExitFailure, ""),
		},
		{
			name:         "a listed status is accepted",
			allowedCodes: []int{shell.ExitSuccess, shell.ExitFailure},
			reply:        shelltest.Fail(shell.ExitFailure, ""),
			wantRan:      true,
		},
		{
			name:         "success is an error when it is not listed",
			allowedCodes: []int{shell.ExitFailure},
			reply:        shelltest.Succeed(""),
			wantRan:      true,
			wantErr:      true,
		},
		{
			name:    "an unlisted status is an error",
			reply:   shelltest.Fail(exitCustom, ""),
			wantRan: true,
			wantErr: true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			newShell := shelltest.New
			if tt.isDryRun {
				newShell = shelltest.NewDryRun
			}
			sh, fake := newShell(t)
			fake.Answer("tool", tt.reply)
			cmd := sh.Command("tool")
			if tt.allowedCodes != nil {
				cmd.AllowExitCodes(tt.allowedCodes...)
			}

			err := cmd.Run(t.Context())

			if (err != nil) != tt.wantErr {
				t.Errorf("err = %v, want error: %v", err, tt.wantErr)
			}
			if ran := len(fake.Calls("tool")) == 1; ran != tt.wantRan {
				t.Errorf("ran = %v, want %v", ran, tt.wantRan)
			}
			if tt.isDryRun && !slices.Equal(fake.Skipped(), []string{"tool"}) {
				t.Errorf("skipped = %q, want the command", fake.Skipped())
			}
		})
	}
}

func TestCommand_RunMissingProgram(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("missing", func(shelltest.Call) shelltest.Reply {
		return shelltest.Reply{Err: exec.ErrNotFound}
	})
	err := sh.Command("missing").Run(t.Context())
	if !errors.Is(err, exec.ErrNotFound) ||
		!strings.Contains(err.Error(), "command not found: missing") {
		t.Errorf("err = %v, want it to say the command was not found", err)
	}
}

func TestCommand_Read(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name            string
		isDryRun        bool
		reply           shelltest.Handler
		want            string
		wantErrExitCode int
		wantStderr      string
	}{
		{
			name:  "trailing newlines are trimmed",
			reply: shelltest.Succeed("one\ntwo\n\n"),
			want:  "one\ntwo",
		},
		{name: "a dry run still reads", isDryRun: true, reply: shelltest.Succeed("x\n"), want: "x"},
		{
			name:            "a failure carries the stderr",
			reply:           shelltest.Fail(exitCustom, "boom"),
			wantErrExitCode: exitCustom,
			wantStderr:      "boom",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			newShell := shelltest.New
			if tt.isDryRun {
				newShell = shelltest.NewDryRun
			}
			sh, fake := newShell(t)
			fake.Answer("tool", tt.reply)

			got, err := sh.Command("tool").Read(t.Context())

			if tt.wantErrExitCode == shell.ExitSuccess {
				if err != nil || got != tt.want {
					t.Errorf("Read = %q, %v, want %q", got, err, tt.want)
				}
				return
			}
			failure, ok := errors.AsType[*shell.CommandError](err)
			if !ok || failure.ExitCode != tt.wantErrExitCode || failure.Stderr != tt.wantStderr ||
				!strings.Contains(err.Error(), tt.wantStderr) {
				t.Errorf(
					"err = %v, want a CommandError with status %d and stderr %q",
					err,
					tt.wantErrExitCode,
					tt.wantStderr,
				)
			}
		})
	}
}

func TestCommand_Options(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("tool", shelltest.Succeed(""))

	_, err := sh.Command("tool", "-x").
		Input("hello").
		Env("A=1").
		Env("B=2").
		Dir("/work").
		Read(t.Context())
	if err != nil {
		t.Fatal(err)
	}
	got := fake.Calls("tool")
	if len(got) != 1 || !slices.Equal(got[0].Argv, []string{"tool", "-x"}) ||
		got[0].Dir != "/work" ||
		!slices.Equal(got[0].Env, []string{"A=1", "B=2"}) ||
		got[0].Stdin != "hello" {
		t.Errorf("calls = %+v", got)
	}
}

func TestCommand_ReadResult(t *testing.T) {
	t.Parallel()
	reply := func(shelltest.Call) shelltest.Reply {
		return shelltest.Reply{Stdout: "out\n", Stderr: "err\n", ExitCode: exitOther}
	}
	tests := []struct {
		name     string
		command  func(*shell.Command) *shell.Command
		wantErr  bool
		wantCode int
	}{
		{
			"a status that nobody allowed is an error",
			func(c *shell.Command) *shell.Command { return c },
			true,
			shell.ExitSuccess,
		},
		{
			"a listed status is a result",
			func(c *shell.Command) *shell.Command {
				return c.AllowExitCodes(shell.ExitSuccess, exitOther)
			},
			false,
			exitOther,
		},
		{
			"any status is a result when asked",
			func(c *shell.Command) *shell.Command { return c.AllowAnyExitCode() },
			false,
			exitOther,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("tool", reply)

			got, err := tt.command(sh.Command("tool")).ReadResult(t.Context())

			if (err != nil) != tt.wantErr {
				t.Fatalf("err = %v, want error: %t", err, tt.wantErr)
			}
			if !tt.wantErr &&
				(got.ExitCode != tt.wantCode || got.Stdout != "out\n" || got.Stderr != "err\n") {
				t.Errorf("got %+v", got)
			}
		})
	}
}

func withMinLevel(level slog.Level) shell.Option {
	return shell.WithLogHandler(func(next slog.Handler) slog.Handler {
		return &levelHandler{Handler: next, level: level}
	})
}

type levelHandler struct {
	slog.Handler
	level slog.Level
}

func (h *levelHandler) Enabled(ctx context.Context, level slog.Level) bool {
	return level >= h.level && h.Handler.Enabled(ctx, level)
}

func TestCommand_StreamLogging(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name        string
		level       slog.Level
		isSensitive bool
		want        []string
		wantAbsent  []string
	}{
		{
			"info shows the command only",
			slog.LevelInfo,
			false,
			[]string{"$ printf '%s\\n' 'in' | tool"},
			[]string{"! err", "> out", "< in", "exit status 0"},
		},
		{
			"debug adds stderr and the exit status",
			slog.LevelDebug,
			false,
			[]string{"$ printf '%s\\n' 'in' | tool", "! err", "exit status 0"},
			[]string{"> out", "< in"},
		},
		{
			"trace adds stdin and stdout",
			logging.LevelTrace,
			false,
			[]string{"$ printf '%s\\n' 'in' | tool", "< in", "> out", "! err"},
			nil,
		},
		{
			"sensitive hides stdin and stdout at every level",
			logging.LevelTrace,
			true,
			[]string{"$ tool < (hidden)", "! err"},
			[]string{"> out", "< in"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t, withMinLevel(tt.level))
			fake.Answer("tool", func(shelltest.Call) shelltest.Reply {
				return shelltest.Reply{Stdout: "out\n", Stderr: "err\n"}
			})
			command := sh.Command("tool").Input("in\n")
			if tt.isSensitive {
				command.Sensitive()
			}

			if _, err := command.Read(t.Context()); err != nil {
				t.Fatal(err)
			}

			messages := fake.Messages()
			for _, want := range tt.want {
				if !slices.Contains(messages, want) {
					t.Errorf("missing %q in %q", want, messages)
				}
			}
			for _, absent := range tt.wantAbsent {
				if slices.Contains(messages, absent) {
					t.Errorf("found %q in %q", absent, messages)
				}
			}
		})
	}
}

func TestCommand_Quiet(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t, withMinLevel(slog.LevelInfo))
	fake.Answer("tool", shelltest.Succeed(""))

	if err := sh.Command("tool").Quiet().Run(t.Context()); err != nil {
		t.Fatal(err)
	}

	if messages := fake.Messages(); len(messages) != 0 {
		t.Errorf("a quiet command was announced at info level: %q", messages)
	}
}

func TestCommand_SurviveInterrupt(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		survive bool
		wantRan bool
	}{
		{"an interrupt stops a plain command", false, false},
		{"an interrupt does not stop this command", true, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("less", shelltest.Succeed(""))
			ctx, interrupt := context.WithCancel(t.Context())
			interrupt()
			command := sh.Command("less")
			if tt.survive {
				command.SurviveInterrupt()
			}

			err := command.Run(ctx)

			if ran := len(fake.Calls("less")) == 1; ran != tt.wantRan {
				t.Errorf("ran = %v, err = %v, want ran %v", ran, err, tt.wantRan)
			}
		})
	}
}

func TestCommand_Interactive(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name          string
		command       func(*shell.Shell) *shell.Command
		isInteractive bool
	}{
		{
			"no terminal input by default",
			func(sh *shell.Shell) *shell.Command { return sh.Command("prog") },
			false,
		},
		{
			"the terminal when asked",
			func(sh *shell.Shell) *shell.Command { return sh.Command("prog").Interactive() },
			true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("prog", shelltest.Succeed(""))

			if err := tt.command(sh).Run(t.Context()); err != nil {
				t.Fatal(err)
			}

			if got := fake.Calls("prog")[0].IsInteractive; got != tt.isInteractive {
				t.Errorf("IsInteractive = %t, want %t", got, tt.isInteractive)
			}
		})
	}
}

func TestCommand_String(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name string
		argv []string
		want string
	}{
		{"plain words stay plain", []string{"git", "status"}, "git status"},
		{"spaces are quoted", []string{"echo", "a b"}, "echo 'a b'"},
		{"single quotes survive", []string{"echo", "it's"}, `echo "it's"`},
		{"empty argument", []string{"echo", ""}, "echo ''"},
		{"metacharacters", []string{"echo", "a;b"}, "echo 'a;b'"},
		{
			"an option value needs no quote",
			[]string{"git", "log", "--short=6"},
			"git log --short=6",
		},
		{
			"only the value of an option is quoted",
			[]string{"tar", "--transform=s@a b@c@"},
			"tar --transform='s@a b@c@'",
		},
	}
	sh, _ := shelltest.New(t)
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := sh.Command(tt.argv[0], tt.argv[1:]...).String(); got != tt.want {
				t.Errorf("String() = %s, want %s", got, tt.want)
			}
		})
	}
}

func FuzzCommand_String(f *testing.F) {
	f.Add("a b")
	f.Add("it's")
	f.Add("$(rm -rf /)")
	f.Add("")
	f.Add("line\nbreak")
	f.Fuzz(func(t *testing.T, arg string) {
		if strings.ContainsRune(arg, 0) || !utf8.ValidString(arg) {
			t.Skip()
		}
		sh := shell.New(slog.New(slog.DiscardHandler))
		line := sh.Command("echo", arg).String()

		file, err := syntax.NewParser().Parse(strings.NewReader(line), "")
		if err != nil {
			t.Fatalf("%q does not parse: %v", line, err)
		}
		call, ok := file.Stmts[0].Cmd.(*syntax.CallExpr)
		if len(file.Stmts) != 1 || !ok || len(call.Args) != 2 {
			t.Fatalf("%q is not one command with one argument", line)
		}
		var got strings.Builder
		cfg := expand.Config{Env: expand.ListEnviron()}
		fields, err := expand.Fields(&cfg, call.Args[1])
		if err != nil || len(fields) != 1 {
			t.Fatalf("%q expands to %q, %v", line, fields, err)
		}
		got.WriteString(fields[0])
		if got.String() != arg {
			t.Errorf("%q reads back as %q, want %q", line, got.String(), arg)
		}
	})
}
