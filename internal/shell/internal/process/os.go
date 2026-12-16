package process

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"syscall"
	"time"
)

const interruptGrace = 5 * time.Second

const SignalExitBase = 128

type OS struct{}

var _ Runner = OS{}

func (OS) LookPath(name string) (string, error) { return exec.LookPath(name) }

func (OS) Run(ctx context.Context, spec Spec) Exit {
	return exitFromError(execCommand(ctx, spec).Run())
}

func (OS) RunPipeline(
	ctx context.Context,
	specs []Spec,
	onProgress func(bytes int),
) ([]Exit, error) {
	procs := make([]*exec.Cmd, len(specs))
	for i, spec := range specs {
		procs[i] = execCommand(ctx, spec)
		procs[i].Stdout = nil
	}
	procs[len(procs)-1].Stdout = specs[len(specs)-1].Stdout

	links, err := createPipes(procs, onProgress)
	defer func() {
		for _, link := range links {
			link.close()
		}
	}()
	if err != nil {
		return nil, err
	}

	exits := make([]Exit, len(procs))
	if !startProcesses(procs, links, onProgress != nil, exits) {
		return exits, nil
	}
	waitProcesses(procs, links, exits)
	return exits, nil
}

func execCommand(ctx context.Context, spec Spec) *exec.Cmd {
	// security: the program receives argv as it is. Argv never goes through a shell,
	// so no shell interprets any part of it.
	proc := exec.CommandContext(ctx, spec.Argv[0], spec.Argv[1:]...)
	proc.Dir = spec.Dir
	if len(spec.Env) > 0 {
		proc.Env = append(os.Environ(), spec.Env...)
	}
	proc.Stdin, proc.Stdout, proc.Stderr = spec.Stdin, spec.Stdout, spec.Stderr
	if spec.IsInteractive && spec.Stdin == nil {
		proc.Stdin = os.Stdin
	}
	// Ctrl-C sends an interrupt first. After the grace period, the program kills a process
	// that ignores the interrupt.
	proc.Cancel = func() error { return proc.Process.Signal(os.Interrupt) }
	proc.WaitDelay = interruptGrace
	return proc
}

func exitFromError(err error) Exit {
	if err == nil {
		return Exit{}
	}
	if exit, ok := errors.AsType[*exec.ExitError](err); ok {
		if status, ok := exit.Sys().(syscall.WaitStatus); ok && status.Signaled() {
			return Exit{Code: SignalExitBase + int(status.Signal()), Signal: status.Signal()}
		}
		return Exit{Code: exit.ExitCode()}
	}
	return Exit{Err: err}
}
