package cli

import (
	"context"
	"errors"
	"os/exec"

	"github.com/hanselrd/dotfiles/internal/shell"
)

var ErrDeclined = errors.New("declined")

func exitStatus(err error, isInterrupted, isParsed bool) int {
	switch {
	case err == nil:
		return shell.ExitSuccess
	case isInterrupted:
		return shell.ExitInterrupt
	case !isParsed, isUsageError(err):
		return shell.ExitUsage
	case errors.Is(err, exec.ErrNotFound):
		return shell.ExitNotFound
	default:
		return shell.ExitFailure
	}
}

type UsageError struct{ Err error }

func (e *UsageError) Error() string { return e.Err.Error() }

func (e *UsageError) Unwrap() error { return e.Err }

func isUsageError(err error) bool {
	_, ok := errors.AsType[*UsageError](err)
	return ok
}

func isInterrupt(ctx context.Context, err error) bool {
	return ctx.Err() != nil || errors.Is(err, context.Canceled)
}
