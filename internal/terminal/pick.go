package terminal

import (
	"context"
	"fmt"
	"strings"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
)

// When the user presses Esc or Ctrl-C, PickOne also wraps context.Canceled, so that the app
// exits with the status of Ctrl-C.
var ErrNothingPicked = fmt.Errorf("nothing picked: %w", cli.ErrDeclined)

// These exit statuses of fzf mean that the user chose nothing. fzf did not fail.
const (
	ExitFzfNoMatch  = shell.ExitFailure
	ExitFzfCanceled = shell.ExitInterrupt
)

func PickOne(ctx context.Context, sh *shell.Shell, options []string) (string, error) {
	// The options come from the caller and can hold data that must stay out of the log.
	pick := sh.Command("fzf", "-e").
		Input(strings.Join(options, "\n")).
		Sensitive().
		AllowExitCodes(shell.ExitSuccess, ExitFzfNoMatch, ExitFzfCanceled)
	result, err := pick.ReadResult(ctx)
	if err != nil {
		return "", err
	}
	switch result.ExitCode {
	case shell.ExitSuccess:
	case ExitFzfCanceled:
		return "", fmt.Errorf("%w: %w", ErrNothingPicked, context.Canceled)
	default:
		return "", ErrNothingPicked
	}
	first, _, _ := strings.Cut(result.Stdout, "\n")
	return first, nil
}
