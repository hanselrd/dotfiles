package shelltest_test

import (
	"context"
	"fmt"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func Example() {
	// In a real test, this is the t of the test.
	t := &testing.T{}
	ctx := context.Background()

	sh, fake := shelltest.New(t)
	fake.Answer("git", shelltest.Succeed("main\n"))
	branch, _ := sh.Command("git", "branch", "--show-current").Read(ctx)
	fmt.Println(branch, fake.Commands())

	dry, dryFake := shelltest.NewDryRun(t)
	_ = dry.Command("rm", "-rf", "build").Run(ctx)
	fmt.Println(dryFake.Commands(), dryFake.Skipped())
	// Output:
	// main [git branch --show-current]
	// [] [rm -rf build]
}
