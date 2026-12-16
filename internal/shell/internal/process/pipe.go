package process

import (
	"fmt"
	"io"
	"os"
	"os/exec"
)

const progressLinkIndex = 0

// createPipes returns every pipe that it created, also when it fails, so that the caller can
// close them.
func createPipes(procs []*exec.Cmd, onProgress func(bytes int)) ([]pipe, error) {
	links := make([]pipe, 0, len(procs)-1)
	for i := range len(procs) - 1 {
		reader, writer, err := os.Pipe()
		if err != nil {
			return links, fmt.Errorf("creating a pipe: %w", err)
		}
		links = append(links, pipe{reader: reader, writer: writer})
		procs[i].Stdout = writer
		procs[i+1].Stdin = reader
		if i == progressLinkIndex && onProgress != nil {
			// A reader that is not an *os.File makes exec copy the bytes. The copy lets
			// the program count them.
			procs[i+1].Stdin = io.TeeReader(reader, byteCounter(onProgress))
		}
	}
	return links, nil
}

func startProcesses(procs []*exec.Cmd, links []pipe, hasProgress bool, exits []Exit) bool {
	for i, proc := range procs {
		if err := proc.Start(); err != nil {
			stopStarted(procs[:i], exits)
			exits[i] = Exit{Err: err}
			return false
		}
		// The child has its own copy of its pipe ends now. When the program closes its
		// copy, end-of-file and SIGPIPE can travel along the pipeline.
		if i < len(links) {
			_ = links[i].writer.Close()
		}
		isReadByUs := hasProgress && i-1 == progressLinkIndex
		if i > 0 && !isReadByUs {
			_ = links[i-1].reader.Close()
		}
	}
	return true
}

func stopStarted(started []*exec.Cmd, exits []Exit) {
	for i, proc := range started {
		// Best effort: the process can have ended already.
		_ = proc.Process.Kill()
		exits[i] = exitFromError(proc.Wait())
	}
}

// waitProcesses waits from the last process to the first. When a process ends, the program
// closes its input. This stops the previous process from blocking on a full pipe.
func waitProcesses(procs []*exec.Cmd, links []pipe, exits []Exit) {
	for i := len(procs) - 1; i >= 0; i-- {
		exits[i] = exitFromError(procs[i].Wait())
		if i > 0 {
			_ = links[i-1].reader.Close()
		}
	}
}

type pipe struct {
	reader *os.File
	writer *os.File
}

func (p pipe) close() {
	_ = p.reader.Close()
	_ = p.writer.Close()
}

type byteCounter func(bytes int)

func (b byteCounter) Write(p []byte) (int, error) {
	b(len(p))
	return len(p), nil
}
