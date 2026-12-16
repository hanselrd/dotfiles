package secrets

import (
	"context"
	"errors"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/parallel"
	"github.com/hanselrd/dotfiles/internal/shell"
)

type plan struct {
	operation operation
	workspace workspace
	secrets   []secret
}

func loadPlan(
	ctx context.Context,
	sh *shell.Shell,
	operation operation,
	args []string,
) (loaded plan, err error) {
	workspace, err := loadWorkspace(ctx, sh)
	if err != nil {
		return plan{}, err
	}
	defer func() {
		if err != nil {
			err = errors.Join(err, workspace.close())
		}
	}()
	names, err := workspace.resolveNames(args)
	if err != nil {
		return plan{}, err
	}
	// Decryption is slow and each secret is independent, so all secrets load in parallel.
	secrets, err := parallel.Map(ctx, names,
		func(ctx context.Context, name string) (secret, error) {
			return loadSecret(ctx, sh, workspace, name)
		})
	if err != nil {
		return plan{}, err
	}
	return plan{operation: operation, workspace: workspace, secrets: secrets}, nil
}

func (p plan) changes() []secret {
	return lo.Filter(p.secrets, func(secret secret, _ int) bool {
		return p.operation.decide(secret.state).isChange
	})
}

func (p plan) rows() []planRow {
	return lo.FilterMap(p.secrets, func(secret secret, _ int) (planRow, bool) {
		decision := p.operation.decide(secret.state)
		return planRow{label: decision.label, name: secret.name, note: decision.note},
			!decision.isSilent()
	})
}

func (p plan) print(ctx context.Context, sh *shell.Shell) error {
	if rows := p.rows(); len(rows) > 0 {
		if err := printPlanTable(sh.Stdout(), rows); err != nil {
			return err
		}
	}
	if len(p.changes()) == 0 {
		p.printNothingPending(ctx, sh)
		return nil
	}
	changed := lo.Filter(p.secrets, func(secret secret, _ int) bool {
		return secret.state == stateChanged
	})
	if len(changed) == 0 {
		return nil
	}
	// security: a diff holds plaintext, so a redirect must not keep it.
	if !p.operation.isReadOnly() && !sh.IsOutputTerminal() {
		sh.Logger().InfoContext(ctx, `run "secrets diff" to see the changes`)
		return nil
	}
	return printDiff(ctx, sh, p.workspace, p.operation, changed)
}

func (p plan) printNothingPending(ctx context.Context, sh *shell.Shell) {
	unchecked := lo.CountBy(
		p.secrets,
		func(secret secret) bool { return secret.state == stateNoKey },
	)
	if unchecked == 0 {
		sh.Logger().InfoContext(ctx, "up to date")
		return
	}
	sh.Logger().
		WarnContext(ctx, "nothing to change, but some secrets were not checked", "count", unchecked)
}

func withPlan(
	ctx context.Context,
	sh *shell.Shell,
	operation operation,
	args []string,
	use func(plan plan) error,
) (err error) {
	plan, err := loadPlan(ctx, sh, operation, args)
	if err != nil {
		return err
	}
	defer func() { err = errors.Join(err, plan.workspace.close()) }()

	if err := hardenExposedFiles(
		ctx,
		sh,
		plan.operation,
		plan.workspace,
		plan.secrets,
	); err != nil {
		return err
	}
	return use(plan)
}
