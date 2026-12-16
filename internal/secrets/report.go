package secrets

import (
	"fmt"
	"io"

	"charm.land/lipgloss/v2"
	"charm.land/lipgloss/v2/table"
	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/palette"
)

type label int

const (
	labelNone label = iota
	labelChanged
	labelNew
	labelRestore
	labelSkipped
	labelEncrypted
	labelDecrypted
	labelOverwrite
)

var labelNames = [...]string{
	labelNone:      "",
	labelChanged:   "changed",
	labelNew:       "new",
	labelRestore:   "restore",
	labelSkipped:   "skipped",
	labelEncrypted: "encrypted",
	labelDecrypted: "decrypted",
	labelOverwrite: "overwrite",
}

var _ fmt.Stringer = label(0)

func (l label) String() string {
	if l < 0 || int(l) >= len(labelNames) {
		return fmt.Sprintf("label(%d)", int(l))
	}
	return labelNames[l]
}

var labelStyles = [...]lipgloss.Style{
	labelNone:      lipgloss.NewStyle(),
	labelChanged:   lipgloss.NewStyle().Foreground(palette.Changed),
	labelNew:       lipgloss.NewStyle().Foreground(palette.Added),
	labelRestore:   lipgloss.NewStyle().Foreground(palette.Restored),
	labelSkipped:   lipgloss.NewStyle().Foreground(palette.Muted),
	labelEncrypted: lipgloss.NewStyle().Foreground(palette.Done).Bold(true),
	labelDecrypted: lipgloss.NewStyle().Foreground(palette.Done).Bold(true),
	labelOverwrite: lipgloss.NewStyle().Foreground(palette.Danger).Bold(true),
}

func (l label) style() lipgloss.Style { return labelStyles[l] }

const (
	labelColumn = 0
	noteColumn  = 2
	cellPadding = 1
)

var resultWidth = lo.Max(lo.Map(labelNames[:], func(name string, _ int) int { return len(name) }))

func printResult(out io.Writer, result label, name string) error {
	_, err := lipgloss.Fprintln(
		out,
		result.style().Render(fmt.Sprintf("%-*s", resultWidth, result)),
		name,
	)
	return err
}

type planRow struct {
	label label
	name  string
	note  string
}

func printPlanTable(out io.Writer, rows []planRow) error {
	cell := lipgloss.NewStyle().Padding(0, cellPadding)
	cells := lo.Map(rows, func(row planRow, _ int) []string {
		return []string{row.label.String(), row.name, row.note}
	})
	grid := table.New().
		Border(lipgloss.RoundedBorder()).
		BorderStyle(lipgloss.NewStyle().Faint(true)).
		Headers("ACTION", "SECRET", "NOTE").
		Rows(cells...).
		StyleFunc(func(row, column int) lipgloss.Style {
			switch {
			case row == table.HeaderRow:
				return cell.Bold(true)
			case column == labelColumn:
				return rows[row].label.style().Padding(0, cellPadding)
			case column == noteColumn:
				return cell.Faint(true)
			}
			return cell
		})
	_, err := lipgloss.Fprintln(out, grid)
	return err
}
