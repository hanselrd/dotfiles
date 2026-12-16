package secrets

import (
	"crypto/rand"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"syscall"
)

const (
	ownerExecuteBit = 0o100

	temporarySuffix = ".tmp-"
)

// Any other stat error is an error, so a blocked path does not look absent.
func findRegularFile(root *os.Root, name string) (size int64, found bool, err error) {
	info, err := root.Stat(name)
	switch {
	case errors.Is(err, fs.ErrNotExist), errors.Is(err, syscall.ENOTDIR):
		return 0, false, nil
	case err != nil:
		return 0, false, err
	case !info.Mode().IsRegular():
		return 0, false, nil
	}
	return info.Size(), true, nil
}

func isNonEmptyFile(root *os.Root, name string) bool {
	size, found, err := findRegularFile(root, name)
	return err == nil && found && size > 0
}

// The rename replaces the old file in one step. An interrupt leaves the old plaintext and
// never a partial one.
func writePrivateFile(root *os.Root, name string, data []byte) error {
	if err := root.MkdirAll(filepath.Dir(name), dirMode); err != nil {
		return fmt.Errorf("creating the directory: %w", err)
	}
	mode := privateFileMode
	info, err := root.Lstat(name)
	switch {
	case errors.Is(err, fs.ErrNotExist):
	case err != nil:
		return fmt.Errorf("checking the file: %w", err)
	case !info.Mode().IsRegular():
		return fmt.Errorf("%s is not a regular file", name)
	case info.Mode()&ownerExecuteBit != 0:
		mode = privateExecutableMode
	}

	// security: O_EXCL and a random name mean that nobody can plant a link at this name.
	temporary := name + temporarySuffix + rand.Text()
	file, err := root.OpenFile(temporary, os.O_WRONLY|os.O_CREATE|os.O_EXCL, mode)
	if err != nil {
		return fmt.Errorf("opening the file: %w", err)
	}
	if err := closeAfter(file, writeWithMode(file, data, mode)); err != nil {
		return errors.Join(err, root.Remove(temporary))
	}
	if err := root.Rename(temporary, name); err != nil {
		return errors.Join(fmt.Errorf("replacing the file: %w", err), root.Remove(temporary))
	}
	return nil
}

func writeWithMode(file *os.File, data []byte, mode os.FileMode) error {
	if err := file.Chmod(mode); err != nil {
		return fmt.Errorf("setting the mode: %w", err)
	}
	if _, err := file.Write(data); err != nil {
		return fmt.Errorf("writing the data: %w", err)
	}
	return nil
}

func closeAfter(file *os.File, err error) error {
	return errors.Join(err, file.Close())
}
