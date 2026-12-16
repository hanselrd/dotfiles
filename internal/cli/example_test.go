package cli_test

import (
	"context"
	"fmt"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
)

func ExampleNew() {
	app := cli.New("greet NAME", "Say hello", "greet world")
	app.SetAction(cli.OneArg(func(_ context.Context, _ *shell.Shell, name string) error {
		fmt.Println("hello", name)
		return nil
	}))

	status := app.Run(context.Background(), []string{"world"})
	fmt.Println("exit status", status)
	// Output:
	// hello world
	// exit status 0
}
