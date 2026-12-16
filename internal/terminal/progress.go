package terminal

import (
	"context"
	"io"
	"os"
	"strings"
	"sync/atomic"
	"time"

	"charm.land/bubbles/v2/progress"
	"charm.land/lipgloss/v2"
	"github.com/charmbracelet/x/ansi"
	"github.com/dustin/go-humanize"
	"golang.org/x/term"
)

const (
	barWidth    = 32
	minBarWidth = 10
	redrawEvery = 100 * time.Millisecond
	rateWarmup  = time.Second
	// A rate near zero must not overflow a Duration.
	maxTimeLeft = 99 * time.Hour

	clearLine = "\r\x1b[K"
)

type Progress struct {
	out        io.Writer
	isTerminal bool
	label      string
	total      int64
	bar        progress.Model
	startedAt  time.Time

	terminalWidth func() int

	transferred atomic.Int64
}

func NewProgress(out io.Writer, label string, total int64) *Progress {
	return &Progress{
		out:           out,
		isTerminal:    IsTerminal(out),
		label:         label,
		total:         total,
		bar:           progress.New(progress.WithWidth(barWidth), progress.WithDefaultBlend()),
		startedAt:     time.Now(),
		terminalWidth: widthOf(out),
	}
}

// widthOf asks at each call, so a resize takes effect. 0 means no limit.
func widthOf(out io.Writer) func() int {
	file, ok := out.(*os.File)
	if !ok {
		return func() int { return 0 }
	}
	return func() int {
		width, _, err := term.GetSize(int(file.Fd()))
		if err != nil {
			return 0
		}
		return width
	}
}

func (p *Progress) Add(n int) { p.transferred.Add(int64(n)) }

// The first frame appears after one redraw interval, so log lines that the program writes right
// after Start do not join the bar.
func (p *Progress) Start(ctx context.Context) (stop func()) {
	if !p.isTerminal {
		return func() {}
	}
	ctx, cancel := context.WithCancel(ctx)
	finished := make(chan struct{})
	go func() {
		defer close(finished)
		ticker := time.NewTicker(redrawEvery)
		defer ticker.Stop()
		for {
			select {
			case <-ctx.Done():
				// A failed draw only costs the bar, and the transfer continues. So no draw
				// reports its error.
				_, _ = io.WriteString(p.out, clearLine)
				return
			case <-ticker.C:
			}
			_, _ = lipgloss.Fprint(p.out, clearLine+p.view(p.terminalWidth()))
		}
	}()
	return func() { cancel(); <-finished }
}

// A line wider than the terminal wraps, and the redraw then leaves its first row behind.
func (p *Progress) view(width int) string {
	transferred := max(0, p.transferred.Load())
	total := max(0, p.total)
	fraction := 0.0
	if total > 0 {
		fraction = min(1, float64(transferred)/float64(total))
	}
	elapsed := time.Since(p.startedAt)
	// security: transferred and total are 0 or more, so the conversions cannot wrap.
	fields := []string{
		"  " + humanize.IBytes(uint64(transferred)),
		" / " + humanize.IBytes(uint64(total)),
	}
	if elapsed > rateWarmup && transferred > 0 {
		rate := float64(transferred) / elapsed.Seconds()
		secondsLeft := max(0, min(float64(total-transferred)/rate, maxTimeLeft.Seconds()))
		remaining := time.Duration(secondsLeft * float64(time.Second)).Round(time.Second)
		fields = append(
			fields,
			"  "+humanize.IBytes(uint64(rate))+"/s",
			"  "+remaining.String()+" left",
		)
	}
	bar := p.bar
	if width <= 0 {
		return p.label + " " + bar.ViewAs(fraction) + strings.Join(fields, "")
	}
	// The last column stays free: some terminals wrap when the cursor reaches it.
	room := width - 1
	// Whole fields leave from the right, so no value shows in part.
	for len(fields) > 0 &&
		ansi.StringWidth(p.label+" "+strings.Join(fields, ""))+minBarWidth > room {
		fields = fields[:len(fields)-1]
	}
	text := strings.Join(fields, "")
	bar.SetWidth(max(minBarWidth, min(barWidth, room-ansi.StringWidth(p.label+" "+text))))
	return ansi.Truncate(p.label+" "+bar.ViewAs(fraction)+text, room, "…")
}
