package main

import (
	"os"
	"syscall"

	"github.com/hanselrd/dotfiles/internal/secrets"
)

func main() {
	// The programs that secrets starts (age, git) create files with the mask of the process.
	syscall.Umask(secrets.GroupAndOtherBits)
	os.Exit(secrets.New().Main())
}
