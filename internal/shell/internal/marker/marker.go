// Package marker holds the markers that package shell writes and package shelltest reads back.
package marker

const (
	Command     = "$ "
	BashCommand = "bash$ "
	DryRun      = "~ (dry-run) "
	Stdin       = "< "
	Stdout      = "> "
	Stderr      = "! "
)
