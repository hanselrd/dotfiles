package secrets

import (
	"context"
	"fmt"
	"io"
	"os"
	"strings"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

func diff(ctx context.Context, sh *shell.Shell, args []string) error {
	return withPlan(ctx, sh, diffOperation, args, func(plan plan) error {
		return plan.print(ctx, sh)
	})
}

func printDiff(
	ctx context.Context,
	sh *shell.Shell,
	workspace workspace,
	operation operation,
	changed []secret,
) error {
	isColored := terminal.HasColor(sh.Stdout())
	options := git.DiffOptions{IsTextNewSide: operation.isDecryptedNewSide, IsColored: isColored}
	var text strings.Builder
	for _, secret := range changed {
		diffText, err := git.FindDiff(
			ctx,
			sh,
			workspace.secretsDir,
			secret.name,
			string(secret.decrypted),
			options,
		)
		if err != nil {
			return fmt.Errorf("comparing %s: %w", secret.name, err)
		}
		fmt.Fprintln(&text, diffText)
	}
	return showText(ctx, sh, text.String())
}

// security: LESSSECURE blocks shell escapes and editing, and LESSHISTFILE=- stops less from
// saving searches.
func pagerEnv() []string {
	env := []string{"LESSSECURE=1", "LESSHISTFILE=-"}
	for _, option := range [][2]string{{"LESS", "FRX"}, {"LV", "-c"}} {
		if _, isSet := os.LookupEnv(option[0]); !isSet {
			env = append(env, option[0]+"="+option[1])
		}
	}
	return env
}

func showText(ctx context.Context, sh *shell.Shell, text string) error {
	// A dry run skips commands, so the pager would show nothing. A pager waits for a key,
	// and -y must not wait.
	if sh.IsDryRun() || sh.IsUnattended() || !sh.IsOutputTerminal() {
		_, err := io.WriteString(sh.Stdout(), text)
		return err
	}
	pager, err := git.FindPager(ctx, sh, "diff")
	if err != nil {
		return err
	}
	if pager == "" {
		_, err = io.WriteString(sh.Stdout(), text)
		return err
	}
	err = sh.Command("sh", "-c", pager).
		Env(pagerEnv()...).
		Input(text).
		Sensitive().
		SurviveInterrupt().
		Run(ctx)
	if err == nil || ctx.Err() != nil {
		return err
	}
	sh.Logger().WarnContext(ctx, "the pager failed, so the diff goes to the output", "error", err)
	_, err = io.WriteString(sh.Stdout(), text)
	return err
}
