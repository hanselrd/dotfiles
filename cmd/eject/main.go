package main

import (
	"os"

	"github.com/hanselrd/dotfiles/internal/eject"
)

func main() { os.Exit(eject.New().Main()) }
