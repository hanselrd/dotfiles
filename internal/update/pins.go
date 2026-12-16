package update

import (
	"context"
	"fmt"
	"regexp"
	"strconv"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/parallel"
	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	loggedCommitLength = 7

	// nixFilePathspec limits the search to Nix sources, so documentation and tests about pins
	// do not count as pins.
	nixFilePathspec = "*.nix"
)

// pinPattern is a PCRE for `git grep -nPo`.
const pinPattern = `(?:version|rev)\s*=\s*(?P<value>.*);\s*#\s*github:` +
	`(?P<owner>[A-Za-z0-9_.-]+)/(?P<repo>[A-Za-z0-9_.-]+)/(?P<ref>\S+)`

var anchoredPinPattern = regexp.MustCompile(`^` + pinPattern)

type pin struct {
	file string
	// 1-based
	line     int
	rawValue string
	owner    string
	repo     string
	ref      string
}

func (p pin) location() string { return p.file + ":" + strconv.Itoa(p.line) }

func parsePins(matches []git.Match) []pin {
	return lo.FilterMap(matches, func(match git.Match, _ int) (pin, bool) {
		parts := anchoredPinPattern.FindStringSubmatch(match.Text)
		if parts == nil {
			return pin{}, false
		}
		group := func(name string) string { return parts[anchoredPinPattern.SubexpIndex(name)] }
		return pin{
			file:     match.File,
			line:     match.Line,
			rawValue: group("value"),
			owner:    group("owner"),
			repo:     group("repo"),
			ref:      group("ref"),
		}, true
	})
}

func updatePins(ctx context.Context, sh *shell.Shell) error {
	pins, err := listPins(ctx, sh)
	if err != nil {
		return err
	}
	commits, err := findLatestCommits(ctx, sh, pins)
	if err != nil {
		return err
	}
	for i, target := range pins {
		if err := ctx.Err(); err != nil {
			return err
		}
		if err := writePin(ctx, sh, target, commits[i]); err != nil {
			return err
		}
	}
	return nil
}

func listPins(ctx context.Context, sh *shell.Shell) ([]pin, error) {
	matches, err := git.ListMatches(ctx, sh, pinPattern, nixFilePathspec)
	if err != nil {
		return nil, err
	}
	return parsePins(matches), nil
}

// findLatestCommits keeps the order of pins. A commit is empty when the ref does not exist.
func findLatestCommits(ctx context.Context, sh *shell.Shell, pins []pin) ([]string, error) {
	// Each lookup is a network round trip, so the lookups run in parallel.
	return parallel.Map(ctx, pins, func(ctx context.Context, target pin) (string, error) {
		url := fmt.Sprintf("https://github.com/%s/%s.git", target.owner, target.repo)
		return git.FindRemoteCommit(ctx, sh, url, target.ref)
	})
}

func writePin(ctx context.Context, sh *shell.Shell, target pin, commit string) error {
	pinLog := sh.Logger().With("pin", target.owner+"/"+target.repo, "at", target.location())
	quotedCommit := strconv.Quote(commit)
	switch {
	case commit == "":
		pinLog.WarnContext(ctx, "pin has no such ref, skipping", "ref", target.ref)
	case target.rawValue == quotedCommit:
		pinLog.DebugContext(ctx, "pin is up to date")
	case !sh.ShouldProceed(ctx, "rewrite "+target.location(),
		"command", sh.Command("sed", "-i", "-e",
			fmt.Sprintf("%ds|%s|%s|", target.line, target.rawValue, quotedCommit),
			"--", target.file).String()):
		pinLog.InfoContext(ctx, "pin would move", "to", shortCommit(commit))
	default:
		err := editFile(target.file, func(text string) string {
			return replaceOnLine(text, target.rawValue, quotedCommit, target.line)
		})
		if err != nil {
			return err
		}
		pinLog.InfoContext(ctx, "pin moved", "to", shortCommit(commit))
	}
	return nil
}

func shortCommit(commit string) string { return commit[:min(len(commit), loggedCommitLength)] }
