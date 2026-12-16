package main

import (
	"os"

	"github.com/hanselrd/dotfiles/internal/update"
)

func main() { os.Exit(update.New().Main()) }
