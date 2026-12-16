// Package process connects package shell to the operating system. It is a package of its
// own, so that tests can replace the operating system with a fake (see shelltest). The fake
// does not become part of the API of package shell.
package process

import (
	"context"
	"io"
	"syscall"
)

type Spec struct {
	Argv []string
	Dir  string
	// KEY=VALUE entries that the process adds to the environment of the caller.
	Env []string
	// nil means no input, or the terminal of the caller when IsInteractive is true.
	Stdin         io.Reader
	Stdout        io.Writer
	Stderr        io.Writer
	IsInteractive bool
}

type Exit struct {
	// Code is 128 plus the signal number when a signal killed the process, as in a shell.
	Code   int
	Signal syscall.Signal

	// Err replaces Code when the process has no exit status. Either it could not start
	// (exec.ErrNotFound when the program does not exist), or it stopped without a status.
	Err error
}

type Runner interface {
	// LookPath wraps exec.ErrNotFound in its error when PATH has no such program.
	LookPath(name string) (string, error)

	Run(ctx context.Context, spec Spec) Exit

	// The Stdin of the first spec and the Stdout of the last spec belong to the pipeline. Every
	// process uses its own Stderr. When onProgress is not nil, RunPipeline calls it with the
	// size of every chunk that goes from the first process to the second. The error reports
	// pipes that RunPipeline could not create. The slice holds the Exit of every process, in
	// the order of specs.
	RunPipeline(ctx context.Context, specs []Spec, onProgress func(bytes int)) ([]Exit, error)
}
