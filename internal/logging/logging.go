package logging

import (
	"image/color"
	"io"
	"log/slog"
	"slices"

	"charm.land/lipgloss/v2"
	"charm.land/log/v2"

	"github.com/hanselrd/dotfiles/internal/palette"
)

const LevelTrace = slog.LevelDebug - (slog.LevelInfo - slog.LevelDebug)

const (
	timeFormat   = "15:04:05"
	badgePadding = 1
)

type namedLevel struct {
	name  string
	level slog.Level
}

const (
	errorStep = iota
	warnStep
	infoStep
	debugStep
	traceStep
)

var levels = [...]namedLevel{
	errorStep: {name: "error", level: slog.LevelError},
	warnStep:  {name: "warn", level: slog.LevelWarn},
	infoStep:  {name: "info", level: slog.LevelInfo},
	debugStep: {name: "debug", level: slog.LevelDebug},
	traceStep: {name: "trace", level: LevelTrace},
}

func levelIndex(name string) int {
	return slices.IndexFunc(
		levels[:],
		func(l namedLevel) bool { return l.name == name },
	)
}

func Level(verbosity int, envLevel string) slog.Level {
	return levelAt(startIndex(envLevel) + verbosity)
}

func QuietLevel(envLevel string) slog.Level {
	return levelAt(min(startIndex(envLevel), warnStep))
}

func startIndex(envLevel string) int {
	if index := levelIndex(envLevel); index >= 0 {
		return index
	}
	return infoStep
}

func levelAt(index int) slog.Level {
	return levels[max(0, min(index, len(levels)-1))].level
}

func New(out io.Writer, prefix string, level slog.Level) *slog.Logger {
	handler := log.NewWithOptions(out, log.Options{
		Prefix:          prefix,
		Level:           log.Level(level),
		ReportTimestamp: true,
		TimeFormat:      timeFormat,
	})
	handler.SetStyles(levelStyles())
	return slog.New(handler)
}

func levelStyles() *log.Styles {
	styles := log.DefaultStyles()
	styles.Timestamp = styles.Timestamp.Faint(true)
	styles.Message = lipgloss.NewStyle()
	styles.Levels = map[log.Level]lipgloss.Style{
		log.Level(slog.LevelError): badge("ERR", palette.BadgeText, palette.Error),
		log.Level(slog.LevelWarn):  badge("WRN", palette.WarnText, palette.Warn),
		log.Level(slog.LevelInfo):  badge("INF", palette.BadgeText, palette.Info),
		log.Level(slog.LevelDebug): badge("DBG", palette.BadgeText, palette.Debug),
		log.Level(LevelTrace):      badge("TRC", palette.BadgeText, palette.Trace),
	}
	return styles
}

func badge(text string, foreground, background color.Color) lipgloss.Style {
	return lipgloss.NewStyle().
		SetString(text).
		Bold(true).
		Padding(0, badgePadding).
		Foreground(foreground).
		Background(background)
}
