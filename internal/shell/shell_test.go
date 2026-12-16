package shell_test

import (
	"errors"
	"os/exec"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestShell_ShouldProceed(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name        string
		newShell    func(testing.TB) (bool, []string)
		wantProceed bool
		wantSkipped []string
	}{
		{
			name: "dry run says no and announces it",
			newShell: func(tb testing.TB) (bool, []string) {
				sh, fake := shelltest.NewDryRun(tb)
				return sh.ShouldProceed(tb.Context(), "write a file"), fake.Skipped()
			},
			wantSkipped: []string{"write a file"},
		},
		{
			name: "a real run says yes and announces nothing as skipped",
			newShell: func(tb testing.TB) (bool, []string) {
				sh, fake := shelltest.New(tb)
				return sh.ShouldProceed(tb.Context(), "write a file"), fake.Skipped()
			},
			wantProceed: true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			proceed, skipped := tt.newShell(t)
			if proceed != tt.wantProceed {
				t.Errorf("ShouldProceed = %v, want %v", proceed, tt.wantProceed)
			}
			if len(skipped) != len(tt.wantSkipped) ||
				(len(skipped) > 0 && skipped[0] != tt.wantSkipped[0]) {
				t.Errorf("skipped = %q, want %q", skipped, tt.wantSkipped)
			}
		})
	}
}

func TestShell_RequirePrograms(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		isDryRun   bool
		missing    []string
		required   []string
		wantErrMsg string
	}{
		{name: "no programs", required: nil},
		{name: "all installed", required: []string{"age", "git"}},
		{
			name:       "one missing",
			missing:    []string{"git"},
			required:   []string{"age", "git"},
			wantErrMsg: "command not found: git",
		},
		{
			name:       "all missing programs, in the order of the caller",
			missing:    []string{"fzf", "age"},
			required:   []string{"git", "fzf", "age"},
			wantErrMsg: "command not found: fzf, age",
		},
		{
			name:       "dry run checks too",
			isDryRun:   true,
			missing:    []string{"nix"},
			required:   []string{"nix"},
			wantErrMsg: "command not found: nix",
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
			fake.Uninstall(tt.missing...)

			err := sh.RequirePrograms(tt.required...)

			if tt.wantErrMsg == "" {
				if err != nil {
					t.Fatalf("RequirePrograms() = %v, want nil", err)
				}
				return
			}
			if !errors.Is(err, exec.ErrNotFound) {
				t.Error("the error does not wrap exec.ErrNotFound")
			}
			if err.Error() != tt.wantErrMsg {
				t.Errorf("Error() = %q, want %q", err.Error(), tt.wantErrMsg)
			}
		})
	}
}
