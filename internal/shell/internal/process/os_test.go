package process_test

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strconv"
	"strings"
	"sync/atomic"
	"syscall"
	"testing"
	"time"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/internal/process"
)

const (
	exitCustom  = 3
	streamBytes = 300_000
	cancelAfter = 100 * time.Millisecond

	maxCancelLatency = 10 * time.Second

	// longSleepSeconds exceeds maxCancelLatency, so the test passes only when a cancel ends the
	// process.
	longSleepSeconds = "60"
)

func sh(script string) process.Spec {
	return process.Spec{Argv: []string{"sh", "-c", script}}
}

func exit(code int) process.Spec {
	return sh("exit " + strconv.Itoa(code))
}

func TestOS_Run(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		spec       process.Spec
		wantCode   int
		wantSignal syscall.Signal
		wantErr    error
	}{
		{name: "success", spec: exit(shell.ExitSuccess)},
		{name: "a status", spec: exit(exitCustom), wantCode: exitCustom},
		{
			name:       "a signal is 128 plus its number",
			spec:       sh("kill -TERM $$"),
			wantCode:   process.SignalExitBase + int(syscall.SIGTERM),
			wantSignal: syscall.SIGTERM,
		},
		{
			name:    "a missing program",
			spec:    process.Spec{Argv: []string{"definitely-not-installed"}},
			wantErr: exec.ErrNotFound,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			exit := process.OS{}.Run(t.Context(), tt.spec)
			if exit.Code != tt.wantCode || exit.Signal != tt.wantSignal ||
				!errors.Is(exit.Err, tt.wantErr) {
				t.Errorf("exit = %+v, want code %d, signal %v, err %v",
					exit, tt.wantCode, tt.wantSignal, tt.wantErr)
			}
		})
	}
}

func TestOS_RunOptions(t *testing.T) {
	t.Parallel()
	dir := t.TempDir()
	var stdout, stderr bytes.Buffer
	spec := sh(`cat; printf ' %s %s' "$GREETING" "$(basename "$PWD")"; echo oops >&2`)
	spec.Stdin = strings.NewReader("hello")
	spec.Env = []string{"GREETING=hi"}
	spec.Dir = dir
	spec.Stdout, spec.Stderr = &stdout, &stderr

	if exit := (process.OS{}).Run(t.Context(), spec); exit != (process.Exit{}) {
		t.Fatalf("exit = %+v", exit)
	}
	if want := "hello hi " + filepath.Base(dir); stdout.String() != want {
		t.Errorf("stdout = %q, want %q", &stdout, want)
	}
	if stderr.String() != "oops\n" {
		t.Errorf("stderr = %q", &stderr)
	}
}

func TestOS_RunPipeline(t *testing.T) {
	t.Parallel()
	var stdout bytes.Buffer
	specs := []process.Spec{
		{Argv: []string{"printf", "b\\na\\n"}},
		{Argv: []string{"sort"}},
		{Argv: []string{"cat"}, Stdout: &stdout},
	}
	exits, err := process.OS{}.RunPipeline(t.Context(), specs, nil)
	if err != nil {
		t.Fatal(err)
	}
	if stdout.String() != "a\nb\n" {
		t.Errorf("stdout = %q, want the sorted lines", &stdout)
	}
	for i, exit := range exits {
		if exit != (process.Exit{}) {
			t.Errorf("stage %d exit = %+v", i, exit)
		}
	}
}

func TestOS_RunPipelineProgress(t *testing.T) {
	t.Parallel()
	var seen atomic.Int64
	specs := []process.Spec{
		sh(fmt.Sprintf("head -c %d /dev/zero", streamBytes)),
		sh("wc -c >/dev/null; exit " + strconv.Itoa(exitCustom)),
	}
	exits, err := process.OS{}.RunPipeline(t.Context(), specs, func(n int) { seen.Add(int64(n)) })
	if err != nil {
		t.Fatal(err)
	}
	if exits[0].Code != shell.ExitSuccess || exits[1].Code != exitCustom {
		t.Errorf("exits = %+v, want %d then %d", exits, shell.ExitSuccess, exitCustom)
	}
	if seen.Load() != streamBytes {
		t.Errorf("saw %d bytes, want %d", seen.Load(), streamBytes)
	}
}

func TestOS_RunPipelineReaderQuits(t *testing.T) {
	t.Parallel()
	// `head` quits after one line while `yes` would write forever.
	specs := []process.Spec{{Argv: []string{"yes"}}, sh("head -n 1 >/dev/null")}
	exits, err := process.OS{}.RunPipeline(t.Context(), specs, func(int) {})
	if err != nil {
		t.Fatal(err)
	}
	if exits[0].Signal != syscall.SIGPIPE {
		t.Errorf("yes exit = %+v, want it ended by SIGPIPE", exits[0])
	}
}

func TestOS_RunPipelineStartFailure(t *testing.T) {
	t.Parallel()
	specs := []process.Spec{{Argv: []string{"yes"}}, {Argv: []string{"definitely-not-installed"}}}
	exits, err := process.OS{}.RunPipeline(t.Context(), specs, nil)
	if err != nil {
		t.Fatal(err)
	}
	if !errors.Is(exits[1].Err, exec.ErrNotFound) {
		t.Errorf("exits = %+v, want the second stage not found", exits)
	}
	if exits[0] == (process.Exit{}) || exits[0].Signal != syscall.SIGKILL {
		t.Errorf("first stage exit = %+v, want it killed, not a success", exits[0])
	}
}

// Not parallel: the test replaces os.Stdin.
func TestOS_RunInteractive(t *testing.T) {
	reader, writer, err := os.Pipe()
	if err != nil {
		t.Fatal(err)
	}
	if _, err := writer.WriteString("from the terminal"); err != nil {
		t.Fatal(err)
	}
	if err := writer.Close(); err != nil {
		t.Fatal(err)
	}
	original := os.Stdin
	os.Stdin = reader
	t.Cleanup(func() { os.Stdin = original; _ = reader.Close() })

	tests := []struct {
		name          string
		isInteractive bool
		want          string
	}{
		{"a command that is not interactive gets no input", false, ""},
		{"an interactive command reads the terminal", true, "from the terminal"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var stdout bytes.Buffer
			spec := process.Spec{
				Argv:          []string{"cat"},
				Stdout:        &stdout,
				IsInteractive: tt.isInteractive,
			}

			if exit := (process.OS{}).Run(t.Context(), spec); exit != (process.Exit{}) {
				t.Fatalf("exit = %+v", exit)
			}

			if stdout.String() != tt.want {
				t.Errorf("stdout = %q, want %q", &stdout, tt.want)
			}
		})
	}
}

func TestOS_RunPipelineCanceled(t *testing.T) {
	t.Parallel()
	ctx, cancel := context.WithCancel(t.Context())
	specs := []process.Spec{{Argv: []string{"sleep", longSleepSeconds}}, {Argv: []string{"cat"}}}
	time.AfterFunc(cancelAfter, cancel)

	start := time.Now()
	exits, err := process.OS{}.RunPipeline(ctx, specs, nil)
	if err != nil {
		t.Fatal(err)
	}
	if elapsed := time.Since(start); elapsed > maxCancelLatency {
		t.Errorf("the pipeline took %v after the cancel", elapsed)
	}
	if exits[0].Code == shell.ExitSuccess {
		t.Errorf("sleep exit = %+v, want it interrupted", exits[0])
	}
}
