package secrets

import (
	"context"
	"fmt"
	"slices"
	"strings"

	"github.com/dustin/go-humanize/english"
	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/shell"
	"github.com/hanselrd/dotfiles/internal/terminal"
)

func addApplyCommand(app *cli.App, operation operation, summary string) {
	app.AddCommand(operation.name+" [FILES...]", summary,
		cli.AnyArgs(func(ctx context.Context, sh *shell.Shell, args []string) error {
			return runApply(ctx, sh, operation, args)
		}).RequirePrograms("age", "git", "nix").AsksQuestions(),
		"secrets "+operation.name, "secrets "+operation.name+" -y secrets/gh-token")
}

func runApply(ctx context.Context, sh *shell.Shell, operation operation, args []string) error {
	return withPlan(ctx, sh, operation, args, func(plan plan) error {
		if err := plan.print(ctx, sh); err != nil {
			return err
		}
		changes := plan.changes()
		if len(changes) == 0 {
			return nil
		}
		if err := plan.requireConfirmation(ctx, sh, changes); err != nil {
			return err
		}
		return applyAll(ctx, sh, plan, changes)
	})
}

func (p plan) requireConfirmation(ctx context.Context, sh *shell.Shell, changes []secret) error {
	needConfirmation := lo.Filter(changes, func(secret secret, _ int) bool {
		return p.operation.decide(secret.state).needsConfirmation
	})
	if len(needConfirmation) == 0 {
		return nil
	}
	overwritten := lo.Filter(needConfirmation, func(secret secret, _ int) bool {
		return p.operation.decide(secret.state).label == labelOverwrite
	})
	if len(overwritten) == 0 {
		return terminal.RequireConfirmation(ctx, sh,
			lo.Capitalize(p.operation.name)+" "+english.Plural(len(changes), "secret", "")+"?")
	}
	names := lo.Map(overwritten, func(secret secret, _ int) string { return secret.name })
	return terminal.RequireConfirmation(ctx, sh,
		"Overwrite local edits in "+english.Plural(len(overwritten), "secret", "")+"?",
		strings.Join(names, ", ")+". Git does not keep these edits.")
}

func applyAll(ctx context.Context, sh *shell.Shell, plan plan, secrets []secret) error {
	for _, secret := range secrets {
		if err := ctx.Err(); err != nil {
			return err
		}
		if err := plan.operation.writeSecret(ctx, sh, plan.workspace, secret); err != nil {
			return fmt.Errorf("%s %s: %w", plan.operation.gerund, secret.name, err)
		}
		if sh.IsDryRun() {
			continue
		}
		if err := printResult(sh.Stdout(), plan.operation.result, secret.name); err != nil {
			return err
		}
	}
	return nil
}

func writeEncrypted(
	ctx context.Context,
	sh *shell.Shell,
	workspace workspace,
	secret secret,
) error {
	rule := workspace.rules[secret.name]
	args := []string{"-e"}
	for _, key := range rule.publicKeys {
		args = append(args, "-r", key)
	}
	if rule.isArmored {
		args = append(args, "-a")
	}
	args = append(args, "-o", encryptedName(secret.name))
	return sh.Command("age", args...).
		Dir(workspace.secretsDir).
		InputFrom(secret.name, string(secret.plaintext)).
		Sensitive().
		Run(ctx)
}

// writePlaintext writes with Go, so the file never exists in a wider mode.
func writePlaintext(
	ctx context.Context,
	sh *shell.Shell,
	workspace workspace,
	secret secret,
) error {
	args := slices.Concat(
		[]string{"-d"},
		workspace.privateKeyArgs(),
		[]string{"-o", secret.name, "--", encryptedName(secret.name)},
	)
	equivalent := sh.Command("age", args...).Dir(workspace.secretsDir).String()
	if !sh.ShouldProceed(ctx, "write "+repoRelativePath(secret.name), "command", equivalent) {
		return nil
	}
	if err := writePrivateFile(workspace.root, secret.name, secret.decrypted); err != nil {
		return fmt.Errorf("writing the plaintext: %w", err)
	}
	return nil
}
