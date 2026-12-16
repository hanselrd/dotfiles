package terminal_test

import (
	"context"
	"errors"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

const exitFzfError = 2

func TestPickOne(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name         string
		reply        shelltest.Handler
		want         string
		wantErr      error
		wantCanceled bool
	}{
		{
			"no match",
			shelltest.Fail(terminal.ExitFzfNoMatch, ""),
			"",
			terminal.ErrNothingPicked,
			false,
		},
		{
			"canceled",
			shelltest.Fail(terminal.ExitFzfCanceled, ""),
			"",
			terminal.ErrNothingPicked,
			true,
		},
		{"the first line is the pick", shelltest.Succeed("b\nc\n"), "b", nil, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("fzf", tt.reply)
			got, err := terminal.PickOne(t.Context(), sh, []string{"a", "b"})
			if !errors.Is(err, tt.wantErr) || got != tt.want {
				t.Errorf("got %q, %v; want %q, %v", got, err, tt.want, tt.wantErr)
			}
			if isCanceled := errors.Is(err, context.Canceled); isCanceled != tt.wantCanceled {
				t.Errorf("canceled = %t, want %t", isCanceled, tt.wantCanceled)
			}
		})
	}

	t.Run("a failing fzf is a real failure", func(t *testing.T) {
		t.Parallel()
		sh, fake := shelltest.New(t)
		fake.Answer("fzf", shelltest.Fail(exitFzfError, "boom"))
		if _, err := terminal.PickOne(t.Context(), sh, []string{"a"}); err == nil ||
			errors.Is(err, terminal.ErrNothingPicked) {
			t.Errorf("err = %v, want a real failure", err)
		}
	})
}
