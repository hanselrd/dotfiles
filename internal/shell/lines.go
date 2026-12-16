package shell

import (
	"bytes"
	"io"
)

// maxLoggedLineBytes limits the line that the log shows. A program such as grep -Z writes
// megabytes without a newline, and the log keeps only the start of such a line.
const maxLoggedLineBytes = 4096

type lineWriter struct {
	emit        func(line string)
	partialLine []byte
	isTruncated bool
}

var _ io.Writer = (*lineWriter)(nil)

func (w *lineWriter) Write(p []byte) (int, error) {
	written := len(p)
	for {
		end := bytes.IndexByte(p, '\n')
		if end < 0 {
			w.keep(p)
			return written, nil
		}
		w.keep(p[:end])
		w.emitPending()
		p = p[end+1:]
	}
}

func (w *lineWriter) keep(text []byte) {
	room := maxLoggedLineBytes - len(w.partialLine)
	if len(text) > room {
		text, w.isTruncated = text[:room], true
	}
	w.partialLine = append(w.partialLine, text...)
}

func (w *lineWriter) emitPending() {
	line := string(w.partialLine)
	if w.isTruncated {
		line += "…"
	}
	w.emit(line)
	w.partialLine, w.isTruncated = w.partialLine[:0], false
}

// flush is safe on a nil writer. A nil writer means that the log shows no line.
func (w *lineWriter) flush() {
	if w != nil && (len(w.partialLine) > 0 || w.isTruncated) {
		w.emitPending()
	}
}

func copyLines(dst io.Writer, lines *lineWriter) io.Writer {
	if lines == nil {
		return dst
	}
	return io.MultiWriter(dst, lines)
}
