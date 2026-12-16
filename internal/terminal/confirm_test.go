package terminal_test

import (
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

func TestRequireConfirmation(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name   string
		newSh  func(testing.TB, ...shell.Option) (*shell.Shell, *shelltest.Fake)
		option shell.Option
	}{
		{"the user agreed in advance", shelltest.New, shell.WithUnattended()},
		{"a dry run changes nothing", shelltest.NewDryRun, nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			var options []shell.Option
			if tt.option != nil {
				options = append(options, tt.option)
			}
			sh, _ := tt.newSh(t, options...)

			if err := terminal.RequireConfirmation(t.Context(), sh, "Go on?"); err != nil {
				t.Errorf("err = %v, want no question and no error", err)
			}
		})
	}
}
