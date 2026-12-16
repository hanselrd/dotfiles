package shelltest

import (
	"log/slog"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell"
)

func New(tb testing.TB, options ...shell.Option) (*shell.Shell, *Fake) {
	tb.Helper()
	return newShell(tb, options)
}

func NewDryRun(tb testing.TB, options ...shell.Option) (*shell.Shell, *Fake) {
	tb.Helper()
	return newShell(tb, append([]shell.Option{shell.WithDryRun()}, options...))
}

func newShell(tb testing.TB, options []shell.Option) (*shell.Shell, *Fake) {
	tb.Helper()
	fake := &Fake{tb: tb, handlers: map[string]Handler{}, missing: map[string]bool{}}
	log := slog.New(&logRecorder{fake: fake})
	return shell.New(log, append([]shell.Option{shell.WithRunner(fake)}, options...)...), fake
}

// Option installs the fake into a Shell that the test builds. The original log handler still
// gets each record.
func (f *Fake) Option() shell.Option {
	return func(s *shell.Shell) {
		shell.WithRunner(f)(s)
		shell.WithLogHandler(func(next slog.Handler) slog.Handler {
			return &logRecorder{fake: f, next: next}
		})(s)
	}
}
