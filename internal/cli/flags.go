package cli

import "github.com/spf13/cobra"

type globalFlags struct {
	isDryRun     bool
	isUnattended bool
	isQuiet      bool
	verbosity    int
}

func addGlobalFlags(command *cobra.Command, flags *globalFlags) {
	flagSet := command.PersistentFlags()
	flagSet.BoolVarP(&flags.isDryRun, "dry-run", "n", false,
		"Show what the app would do, and change nothing")
	flagSet.CountVarP(&flags.verbosity, "verbose", "v",
		"Show more log lines (-v for debug, -vv for trace). LOG_LEVEL sets the start level")
	flagSet.BoolVarP(&flags.isQuiet, "quiet", "q", false, "Show only warnings and errors")
}
