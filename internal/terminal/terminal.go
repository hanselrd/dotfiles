// Package terminal imports heavy dependencies (huh, bubbles), so the logging and cli packages,
// which every app uses, must not import it.
package terminal

import (
	"io"
	"os"

	"github.com/charmbracelet/colorprofile"
	"golang.org/x/term"
)

func HasColor(out io.Writer) bool {
	return colorprofile.Detect(out, os.Environ()) >= colorprofile.ANSI
}

func IsTerminal(out io.Writer) bool {
	file, ok := out.(*os.File)
	return ok && term.IsTerminal(int(file.Fd()))
}
