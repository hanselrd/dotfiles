package shelltest

import (
	"sync"
	"syscall"
)

type Call struct {
	Argv  []string
	Dir   string
	Env   []string
	Stdin string

	IsInteractive bool
}

type Reply struct {
	Stdout   string
	Stderr   string
	ExitCode int
	Signal   syscall.Signal
	// Replaces the exit status, like a program that cannot start.
	Err error
}

type Handler func(call Call) Reply

func Succeed(text string) Handler {
	return func(Call) Reply { return Reply{Stdout: text} }
}

func Fail(code int, stderr string) Handler {
	return func(Call) Reply { return Reply{ExitCode: code, Stderr: stderr} }
}

// Sequence answers the first call with the first handler, the second call with the second
// handler, and so on. The last handler answers every later call.
func Sequence(handlers ...Handler) Handler {
	var mu sync.Mutex
	var calls int
	return func(call Call) Reply {
		mu.Lock()
		handler := handlers[min(calls, len(handlers)-1)]
		calls++
		mu.Unlock()
		return handler(call)
	}
}
