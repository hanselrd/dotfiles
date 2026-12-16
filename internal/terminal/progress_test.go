package terminal

import (
	"bytes"
	"io"
	"strings"
	"testing"
	"testing/synctest"
	"time"

	"github.com/charmbracelet/x/ansi"
)

func TestProgress_View(t *testing.T) {
	t.Parallel()
	progress := NewProgress(io.Discard, "archive", 2048)
	progress.Add(1024)
	view := progress.view(0)
	for _, want := range []string{"archive", "50%", "1.0 KiB / 2.0 KiB"} {
		if !strings.Contains(view, want) {
			t.Errorf("view() lacks %q: %q", want, view)
		}
	}
	progress.Add(10_000)
	if view := progress.view(0); !strings.Contains(view, "100%") {
		t.Errorf("an overfull bar should read 100%%: %q", view)
	}
}

func TestProgress_View_TimeLeft(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		total   int64
		done    int
		elapsed time.Duration
		want    string
	}{
		{"a steady rate", 3000, 1000, 10 * time.Second, "20s left"},
		{
			"a rate so low that the time does not fit a duration",
			1 << 40,
			1,
			time.Hour,
			"99h0m0s left",
		},
		{"more bytes than expected", 1000, 5000, 10 * time.Second, "0s left"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			progress := NewProgress(io.Discard, "archive", tt.total)
			progress.Add(tt.done)
			progress.startedAt = time.Now().Add(-tt.elapsed)

			if view := progress.view(0); !strings.Contains(view, tt.want) {
				t.Errorf("view() lacks %q: %q", tt.want, view)
			}
		})
	}
}

func TestProgress_View_Width(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name  string
		width int
		check func(t *testing.T, view string)
	}{
		{"an unknown width does not cut", 0, func(t *testing.T, view string) {
			if !strings.Contains(view, "left") || strings.Contains(view, "…") {
				t.Errorf("view = %q", view)
			}
		}},
		{"a wide terminal keeps the full bar", 200, func(t *testing.T, view string) {
			full := NewProgress(io.Discard, "archive", 1<<40)
			full.Add(1 << 30)
			full.startedAt = time.Now().Add(-10 * time.Second)
			if got, want := ansi.StringWidth(view), ansi.StringWidth(full.view(0)); got != want {
				t.Errorf("view is %d columns, want %d: %q", got, want, view)
			}
		}},
		{
			"a narrow terminal shrinks the bar and keeps the time left", 80,
			func(t *testing.T, view string) {
				if !strings.Contains(view, "left") || strings.Contains(view, "…") {
					t.Errorf("view = %q", view)
				}
			},
		},
		{"a narrow terminal drops whole fields", 40, func(t *testing.T, view string) {
			if !strings.Contains(view, "1.0 GiB / 1.0 TiB") ||
				strings.Contains(view, "/s") || strings.Contains(view, "left") ||
				strings.Contains(view, "…") {
				t.Errorf("view = %q", view)
			}
		}},
		{
			"a terminal too narrow for the label and bar cuts the line", 15,
			func(t *testing.T, view string) {
				if !strings.HasSuffix(view, "…") {
					t.Errorf("view = %q", view)
				}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			progress := NewProgress(io.Discard, "archive", 1<<40)
			progress.Add(1 << 30)
			progress.startedAt = time.Now().Add(-10 * time.Second)

			view := progress.view(tt.width)
			if tt.width > 0 && ansi.StringWidth(view) > tt.width-1 {
				t.Errorf("view is %d columns, terminal has %d: %q",
					ansi.StringWidth(view), tt.width, view)
			}
			tt.check(t, view)
		})
	}
}

func TestProgress_Start(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		isTerminal bool
		wantDraw   bool
	}{
		{"a terminal gets frames and an erase", true, true},
		{"a file gets nothing", false, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			synctest.Test(t, func(t *testing.T) {
				var out bytes.Buffer
				progress := NewProgress(&out, "archive", 100)
				progress.isTerminal = tt.isTerminal
				progress.Add(50)

				stop := progress.Start(t.Context())
				time.Sleep(3 * redrawEvery)
				stop()

				drawn := strings.Contains(out.String(), "archive") &&
					strings.HasSuffix(out.String(), clearLine)
				if drawn != tt.wantDraw || (!tt.wantDraw && out.Len() != 0) {
					t.Errorf("output = %q, want drawn: %t", out.String(), tt.wantDraw)
				}
			})
		})
	}
}
