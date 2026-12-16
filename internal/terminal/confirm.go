package terminal

import (
	"context"
	"errors"
	"fmt"
	"os"
	"strings"

	"charm.land/huh/v2"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
)

var ErrNotTerminal = errors.New(
	"cannot ask for confirmation: stdin is not a terminal (use -y to skip the question)",
)

// Use RequireConfirmation only for a step that loses data that git cannot restore, or that
// changes the system. The details say what the step loses, one line for each item.
//
// A No gives cli.ErrDeclined. Ctrl-C gives cli.ErrDeclined that is also context.Canceled, so
// that the app exits with the status of Ctrl-C.
func RequireConfirmation(
	ctx context.Context,
	sh *shell.Shell,
	question string,
	details ...string,
) error {
	if sh.IsUnattended() || sh.IsDryRun() {
		return nil
	}
	if !IsTerminal(os.Stdin) {
		return ErrNotTerminal
	}
	var yes bool
	confirm := huh.NewConfirm().
		Title(question).
		Description(strings.Join(details, "\n")).
		Affirmative("Yes").
		Negative("No").
		Value(&yes)
	form := huh.NewForm(huh.NewGroup(confirm)).WithTheme(huh.ThemeFunc(huh.ThemeBase16))
	err := form.RunWithContext(ctx)
	switch {
	case errors.Is(err, huh.ErrUserAborted):
		return fmt.Errorf("%w: %w", cli.ErrDeclined, context.Canceled)
	case err != nil:
		return err
	case !yes:
		return cli.ErrDeclined
	}
	return nil
}
