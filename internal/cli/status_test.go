package cli

import (
	"context"
	"errors"
	"fmt"
	"os/exec"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
)

func TestExitStatus(t *testing.T) {
	t.Parallel()
	errFailed := errors.New("failed")
	tests := []struct {
		name          string
		err           error
		isInterrupted bool
		isParsed      bool
		want          int
	}{
		{"success", nil, false, true, shell.ExitSuccess},
		{"success wins over a late cancel", nil, true, true, shell.ExitSuccess},
		{"an error", errFailed, false, true, shell.ExitFailure},
		{"a command line that did not parse", errFailed, false, false, shell.ExitUsage},
		{"a usage error of an action", &UsageError{Err: errFailed}, false, true, shell.ExitUsage},
		{
			"a program that is not installed",
			fmt.Errorf("x: %w", exec.ErrNotFound),
			false,
			true,
			shell.ExitNotFound,
		},
		{"Ctrl-C wins over a failure", errFailed, true, true, shell.ExitInterrupt},
		{
			"Ctrl-C wins over a usage error",
			&UsageError{Err: errFailed},
			true,
			false,
			shell.ExitInterrupt,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := exitStatus(tt.err, tt.isInterrupted, tt.isParsed); got != tt.want {
				t.Errorf("exitStatus = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestIsInterrupt(t *testing.T) {
	t.Parallel()
	canceled, cancel := context.WithCancel(t.Context())
	cancel()
	tests := []struct {
		name string
		ctx  context.Context
		err  error
		want bool
	}{
		{"a live context and an error", t.Context(), errors.New("x"), false},
		{"a canceled context", canceled, errors.New("x"), true},
		{"a cancellation in the error", t.Context(), fmt.Errorf("x: %w", context.Canceled), true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := isInterrupt(tt.ctx, tt.err); got != tt.want {
				t.Errorf("isInterrupt = %t, want %t", got, tt.want)
			}
		})
	}
}
