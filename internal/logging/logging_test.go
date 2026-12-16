package logging_test

import (
	"bytes"
	"log/slog"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/logging"
)

func TestLevel(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name     string
		verbose  int
		isQuiet  bool
		logLevel string
		want     slog.Level
	}{
		{"default is info", 0, false, "", slog.LevelInfo},
		{"-v is debug", 1, false, "", slog.LevelDebug},
		{"-vv is trace", 2, false, "", logging.LevelTrace},
		{"-vvv stops at trace", 3, false, "", logging.LevelTrace},
		{"-q is warn", 0, true, "", slog.LevelWarn},
		{"-q wins over -v", 2, true, "", slog.LevelWarn},
		{"LOG_LEVEL sets the start", 0, false, "debug", slog.LevelDebug},
		{"-v adds to LOG_LEVEL", 1, false, "debug", logging.LevelTrace},
		{"-q never raises LOG_LEVEL", 0, true, "error", slog.LevelError},
		{"-q lowers a talkative LOG_LEVEL", 0, true, "trace", slog.LevelWarn},
		{"unknown LOG_LEVEL means info", 0, false, "loud", slog.LevelInfo},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			got := logging.Level(tt.verbose, tt.logLevel)
			if tt.isQuiet {
				got = logging.QuietLevel(tt.logLevel)
			}
			if got != tt.want {
				t.Errorf("level for -v x%d, quiet %t, LOG_LEVEL %q = %v, want %v",
					tt.verbose, tt.isQuiet, tt.logLevel, got, tt.want)
			}
		})
	}
}

func TestNew_PlainOutput(t *testing.T) {
	t.Parallel()
	var out bytes.Buffer
	log := logging.New(&out, "demo", logging.LevelTrace)

	log.Error("e")
	log.Warn("w")
	log.Info("hello", "count", 3)
	log.Debug("d")
	log.Log(t.Context(), logging.LevelTrace, "t")

	got := out.String()
	for _, want := range []string{"ERR", "WRN", "INF", "DBG", "TRC", "demo", "hello", "count=3"} {
		if !strings.Contains(got, want) {
			t.Errorf("output lacks %q:\n%s", want, got)
		}
	}
	if strings.Contains(got, "\x1b[") {
		t.Errorf("a buffer is not a terminal, but color codes were written:\n%q", got)
	}
}

func TestNew_Level(t *testing.T) {
	t.Parallel()
	var out bytes.Buffer
	log := logging.New(&out, "demo", slog.LevelWarn)
	log.Info("hidden")
	log.Warn("shown")
	if strings.Contains(out.String(), "hidden") || !strings.Contains(out.String(), "shown") {
		t.Errorf("unexpected output:\n%s", &out)
	}
}
