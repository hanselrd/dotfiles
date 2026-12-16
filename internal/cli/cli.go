// Package cli is the command line framework that all apps share. Apps never import Cobra or Fang.
//
// An app is a package under internal/ with a New function, and a main under cmd/ runs it. To run
// the app with nix run, add an entry in modules/apps/default.nix.
package cli

import (
	"context"
	"errors"
	"io"
	"log/slog"
	"os"
	"os/signal"
	"slices"
	"strings"
	"syscall"

	"charm.land/fang/v2"
	"github.com/spf13/cobra"
	"github.com/spf13/pflag"

	"github.com/hanselrd/dotfiles/internal/build"
	"github.com/hanselrd/dotfiles/internal/logging"
	"github.com/hanselrd/dotfiles/internal/shell"
)

type App struct {
	command *cobra.Command
	flags   globalFlags

	shellOptions []shell.Option
	lookupEnv    func(key string) string
	// The logger is nil until PersistentPreRun runs.
	logger   *slog.Logger
	isParsed bool
}

// The first word of usage names the program and its logger. The other words name the arguments.
func New(usage, summary string, examples ...string) *App {
	app := &App{lookupEnv: os.Getenv}
	app.command = &cobra.Command{
		Use:     usage,
		Short:   summary,
		Example: strings.Join(examples, "\n"),
		PersistentPreRun: func(*cobra.Command, []string) {
			app.isParsed = true
			app.createLogger()
		},
	}

	addGlobalFlags(app.command, &app.flags)
	return app
}

func (a *App) Flags() *pflag.FlagSet { return a.command.Flags() }

func (a *App) SetOutput(stdout, stderr io.Writer) {
	a.command.SetOut(stdout)
	a.command.SetErr(stderr)
}

// ErrWriter is where an action writes what is not a log line, for example a progress bar.
func (a *App) ErrWriter() io.Writer { return a.command.ErrOrStderr() }

func (a *App) SetEnv(lookup func(key string) string) { a.lookupEnv = lookup }

func (a *App) SetAction(action Action) {
	a.attachAction(a.command, action)
}

func (a *App) AddCommand(
	usage, summary string,
	action Action,
	examples ...string,
) *pflag.FlagSet {
	command := &cobra.Command{Use: usage, Short: summary, Example: strings.Join(examples, "\n")}
	a.attachAction(command, action)
	a.command.AddCommand(command)
	return command.Flags()
}

func (a *App) attachAction(command *cobra.Command, action Action) {
	command.Args = action.args
	if action.asksQuestions {
		command.Flags().BoolVarP(&a.flags.isUnattended, "yes", "y", false,
			"Answer yes to every question and do not open a pager (non-interactive mode)")
	}
	command.RunE = func(command *cobra.Command, args []string) error {
		options := slices.Concat(
			[]shell.Option{shell.WithOutput(command.OutOrStdout(), command.ErrOrStderr())},
			a.shellOptions,
		)
		if a.flags.isUnattended {
			options = append(options, shell.WithUnattended())
		}
		if a.flags.isDryRun {
			options = append(options, shell.WithDryRun())
		}
		sh := shell.New(a.logger, options...)
		if err := sh.RequirePrograms(action.requiredPrograms...); err != nil {
			return err
		}
		return action.run(command.Context(), sh, args)
	}
}

func (a *App) createLogger() {
	envLevel := a.lookupEnv("LOG_LEVEL")
	level := logging.Level(a.flags.verbosity, envLevel)
	if a.flags.isQuiet {
		level = logging.QuietLevel(envLevel)
	}
	a.logger = logging.New(a.command.ErrOrStderr(), a.command.Name(), level)
}

func (a *App) Main() int {
	ctx, stop := signal.NotifyContext(context.Background(), os.Interrupt, syscall.SIGTERM)
	defer stop()
	// The first Ctrl-C cancels ctx and gives the command a grace period to stop. Then stop
	// restores the default signal action, so a second Ctrl-C ends the wait. The deferred stop
	// cancels ctx when Main returns, so this goroutine always ends.
	go func() { <-ctx.Done(); stop() }()

	return a.Run(ctx, os.Args[1:])
}

func (a *App) Run(ctx context.Context, args []string, options ...shell.Option) int {
	a.shellOptions = options
	a.isParsed = false
	a.flags = globalFlags{}
	// Cobra reads the process arguments when args is nil, so the copy is never nil.
	a.command.SetArgs(append([]string{}, args...))

	err := fang.Execute(ctx, a.command,
		fang.WithVersion(build.Version),
		fang.WithColorSchemeFunc(fang.AnsiColorScheme),
		fang.WithoutCompletions(),
		fang.WithoutManpage(),
		fang.WithErrorHandler(a.errorHandler(ctx)),
	)
	return exitStatus(err, isInterrupt(ctx, err), a.isParsed)
}

func (a *App) errorHandler(ctx context.Context) fang.ErrorHandler {
	return func(out io.Writer, styles fang.Styles, err error) {
		switch {
		case !a.isParsed, isUsageError(err):
			fang.DefaultErrorHandler(out, styles, err)
		case isInterrupt(ctx, err):
			a.logger.WarnContext(ctx, "interrupted")
		case errors.Is(err, ErrDeclined):
			a.logger.WarnContext(ctx, "canceled, nothing changed")
		default:
			// The message is the error text. A CLI has no log aggregation and the user reads
			// this line, so a fixed message with an attribute would hide the error.
			a.logger.ErrorContext(ctx, err.Error())
		}
	}
}
