package shell

import (
	"context"
	"fmt"
	"slices"
	"strings"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/shell/internal/process"
)

type Pipeline struct {
	sh         *Shell
	stages     []*Command
	isQuiet    bool
	onProgress func(bytes int)
}

// Only the first command can have its own stdin.
// Only the last command writes to the stdout of the Shell.
func (s *Shell) Pipeline(first, second *Command, more ...*Command) *Pipeline {
	return &Pipeline{sh: s, stages: slices.Concat([]*Command{first, second}, more)}
}

// Quiet announces the pipeline at debug level, not at info level.
func (p *Pipeline) Quiet() *Pipeline {
	p.isQuiet = true
	return p
}

// OnProgress calls report with the size of every chunk that goes from the first command to
// the second command.
func (p *Pipeline) OnProgress(report func(bytes int)) *Pipeline {
	p.onProgress = report
	return p
}

var _ fmt.Stringer = (*Pipeline)(nil)

func (p *Pipeline) String() string {
	line, _ := p.render()
	return line
}

func (p *Pipeline) render() (line string, needsBash bool) {
	parts := lo.Map(p.stages, func(stage *Command, _ int) string {
		stageLine, isBash := stage.render()
		needsBash = needsBash || isBash
		return stageLine
	})
	return strings.Join(parts, " | "), needsBash
}

// Run fails when any stage fails, like `set -o pipefail`.
func (p *Pipeline) Run(ctx context.Context) error {
	level := announceLevel(p.isQuiet)
	line, needsBash := p.render()
	mark := shellMarker(needsBash)
	if p.sh.isDryRun {
		p.sh.announceSkipped(ctx, level, mark, line)
		return nil
	}
	p.sh.announce(ctx, level, mark, line)

	specs := lo.Map(p.stages, func(stage *Command, _ int) process.Spec {
		spec := stage.spec()
		spec.Stderr = p.sh.stderr
		return spec
	})
	specs[len(specs)-1].Stdout = p.sh.stdout
	exits, err := p.sh.runner.RunPipeline(ctx, specs, p.onProgress)
	if err != nil {
		return fmt.Errorf("running %s: %w", p, err)
	}

	// Report the last failed stage. When a later stage fails, the earlier stages usually end
	// with SIGPIPE, which is the symptom and not the cause.
	for i, exit := range slices.Backward(exits) {
		if err := p.stages[i].check(exit, ""); err != nil {
			return err
		}
	}
	return nil
}
