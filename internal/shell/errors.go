package shell

import (
	"fmt"
	"os/exec"
	"strings"
	"syscall"
)

const (
	maxStderrTailLines = 5
	maxShownArgs       = 8
)

type missingProgramsError struct {
	names []string
}

var _ error = (*missingProgramsError)(nil)

func (e *missingProgramsError) Error() string {
	return "command not found: " + strings.Join(e.names, ", ")
}

func (e *missingProgramsError) Unwrap() error { return exec.ErrNotFound }

type CommandError struct {
	Argv     []string
	ExitCode int
	Signal   syscall.Signal
	// Empty for Run and Pipeline.Run, which do not capture stderr.
	Stderr string
}

var _ error = (*CommandError)(nil)

func (e *CommandError) Error() string {
	command := e.Argv
	omitted := max(0, len(command)-maxShownArgs)
	command = command[:len(command)-omitted]

	message, _ := quoteWords(command...)
	if omitted > 0 {
		message += fmt.Sprintf(" … (+%d more)", omitted)
	}
	if e.Signal != 0 {
		message += " was killed by signal: " + e.Signal.String()
	} else {
		message += fmt.Sprintf(" exited with status %d", e.ExitCode)
	}
	if stderr := strings.TrimSpace(e.Stderr); stderr != "" {
		// The errors are usually at the end of the output.
		lines := strings.Split(stderr, "\n")
		message += ": " + strings.Join(lines[max(0, len(lines)-maxStderrTailLines):], "\n")
	}
	return message
}
