// Package palette uses ANSI colors, which follow the color scheme of the terminal, so the apps
// match the terminal theme.
package palette

import (
	"image/color"

	"charm.land/lipgloss/v2"
)

var (
	Error color.Color = lipgloss.Red
	Warn  color.Color = lipgloss.Yellow
	Info  color.Color = lipgloss.Blue
	Debug color.Color = lipgloss.Magenta
	Trace color.Color = lipgloss.BrightBlack

	Changed  color.Color = lipgloss.Yellow
	Added    color.Color = lipgloss.Green
	Restored color.Color = lipgloss.Cyan
	Done     color.Color = lipgloss.BrightGreen
	Danger   color.Color = lipgloss.BrightRed
	Muted    color.Color = lipgloss.BrightBlack

	BadgeText color.Color = lipgloss.BrightWhite
	WarnText  color.Color = lipgloss.Black
)
