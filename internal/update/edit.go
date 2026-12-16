package update

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

func editFile(path string, edit func(text string) string) error {
	// security: path comes from git grep in this repository, not from the user.
	text, err := os.ReadFile(path)
	if err != nil {
		return fmt.Errorf("reading %s: %w", path, err)
	}
	info, err := os.Stat(path)
	if err != nil {
		return fmt.Errorf("reading the mode of %s: %w", path, err)
	}
	if err := writeAtomically(path, []byte(edit(string(text))), info.Mode().Perm()); err != nil {
		return fmt.Errorf("writing %s: %w", path, err)
	}
	return nil
}

// A rename inside one directory is atomic, so an interrupt never leaves half a file.
func writeAtomically(path string, data []byte, mode os.FileMode) error {
	temporary, err := os.CreateTemp(filepath.Dir(path), ".update-*")
	if err != nil {
		return err
	}
	_, err = temporary.Write(data)
	if err == nil {
		err = temporary.Chmod(mode)
	}
	if closeErr := temporary.Close(); err == nil {
		err = closeErr
	}
	if err == nil {
		err = os.Rename(temporary.Name(), path)
	}
	if err != nil {
		_ = os.Remove(temporary.Name())
	}
	return err
}

func replaceOnLine(text, from, to string, lineNumber int) string {
	lines := strings.SplitAfter(text, "\n")
	if lineNumber < 1 || lineNumber > len(lines) {
		return text
	}
	lines[lineNumber-1] = strings.Replace(lines[lineNumber-1], from, to, 1)
	return strings.Join(lines, "")
}
