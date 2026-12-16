package shelltest

import (
	"context"
	"log/slog"
	"slices"
	"strings"
)

var _ slog.Handler = (*logRecorder)(nil)

type logRecorder struct {
	fake           *Fake
	next           slog.Handler
	inheritedAttrs []slog.Attr
}

func (r *logRecorder) Enabled(ctx context.Context, level slog.Level) bool {
	return r.next == nil || r.next.Enabled(ctx, level)
}

func (r *logRecorder) Handle(ctx context.Context, record slog.Record) error {
	var text strings.Builder
	text.WriteString(record.Message)
	appendAttr := func(attr slog.Attr) bool {
		text.WriteByte(' ')
		text.WriteString(attr.String())
		return true
	}
	for _, attr := range r.inheritedAttrs {
		appendAttr(attr)
	}
	record.Attrs(appendAttr)
	r.fake.mu.Lock()
	r.fake.messages = append(r.fake.messages, record.Message)
	r.fake.logs = append(r.fake.logs, text.String())
	r.fake.mu.Unlock()
	if r.next == nil {
		return nil
	}
	return r.next.Handle(ctx, record)
}

func (r *logRecorder) WithAttrs(attrs []slog.Attr) slog.Handler {
	recorder := &logRecorder{fake: r.fake, inheritedAttrs: slices.Concat(r.inheritedAttrs, attrs)}
	if r.next != nil {
		recorder.next = r.next.WithAttrs(attrs)
	}
	return recorder
}

func (r *logRecorder) WithGroup(name string) slog.Handler {
	recorder := &logRecorder{fake: r.fake, inheritedAttrs: r.inheritedAttrs}
	if r.next != nil {
		recorder.next = r.next.WithGroup(name)
	}
	return recorder
}
