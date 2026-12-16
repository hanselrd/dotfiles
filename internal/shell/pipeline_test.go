package shell_test

import (
	"errors"
	"slices"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestPipeline_Run(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("produce", shelltest.Succeed("data"))
	fake.Answer("consume", shelltest.Succeed(""))
	var progress int
	err := sh.Pipeline(sh.Command("produce"), sh.Command("consume")).
		OnProgress(func(bytes int) { progress += bytes }).
		Run(t.Context())
	if err != nil {
		t.Fatal(err)
	}
	if calls := fake.Calls("consume"); len(calls) != 1 || calls[0].Stdin != "data" {
		t.Errorf("consume got %+v, want the output of produce", calls)
	}
	if progress != len("data") {
		t.Errorf("progress = %d, want %d", progress, len("data"))
	}
}

func TestPipeline_RunFailure(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		first      shelltest.Handler
		second     shelltest.Handler
		wantStatus int
	}{
		{"first fails", shelltest.Fail(exitOther, ""), shelltest.Succeed(""), exitOther},
		{
			"both fail, the rightmost is reported like pipefail",
			shelltest.Fail(exitOther, ""),
			shelltest.Fail(exitCustom, ""),
			exitCustom,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("first", tt.first)
			fake.Answer("second", tt.second)
			err := sh.Pipeline(sh.Command("first"), sh.Command("second")).Run(t.Context())
			failure, ok := errors.AsType[*shell.CommandError](err)
			if !ok || failure.ExitCode != tt.wantStatus {
				t.Errorf("err = %v, want status %d", err, tt.wantStatus)
			}
		})
	}
}

func TestPipeline_RunDryRun(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	if err := sh.Pipeline(sh.Command("false"), sh.Command("cat")).Run(t.Context()); err != nil {
		t.Fatal(err)
	}
	if got := fake.Skipped(); !slices.Equal(got, []string{"false | cat"}) {
		t.Errorf("skipped = %q", got)
	}
	if got := fake.Commands(); len(got) != 0 {
		t.Errorf("a dry run started %q", got)
	}
}
