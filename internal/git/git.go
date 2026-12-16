package git

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	ExitGrepNoMatch = shell.ExitFailure
	ExitDiffDiffers = shell.ExitFailure
	ExitConfigUnset = shell.ExitFailure
)

func FindPager(ctx context.Context, sh *shell.Shell, subcommand string) (string, error) {
	result, err := sh.Command("git", "config", "--get", "pager."+subcommand).
		AllowExitCodes(shell.ExitSuccess, ExitConfigUnset).
		ReadResult(ctx)
	if err != nil {
		return "", fmt.Errorf("finding the pager: %w", err)
	}
	configured := strings.TrimSpace(result.Stdout)
	switch strings.ToLower(configured) {
	case "false", "no", "off", "0":
		return "", nil
	case "", "true", "yes", "on", "1":
		return findDefaultPager(ctx, sh)
	}
	return configured, nil
}

func findDefaultPager(ctx context.Context, sh *shell.Shell) (string, error) {
	pager, err := sh.Command("git", "var", "GIT_PAGER").Read(ctx)
	if err != nil {
		return "", fmt.Errorf("finding the pager: %w", err)
	}
	if pager == "cat" {
		return "", nil
	}
	return pager, nil
}

func FindRepositoryRoot(ctx context.Context, sh *shell.Shell) (string, error) {
	return sh.Command("git", "rev-parse", "--show-toplevel").Read(ctx)
}

func FindShortHeadCommit(ctx context.Context, sh *shell.Shell, length int) (string, error) {
	return sh.Command("git", "rev-parse", "--short="+strconv.Itoa(length), "HEAD").Read(ctx)
}

type Match struct {
	File string
	// 1-based
	Line int
	Text string
}

var (
	matchPattern   = regexp.MustCompile(`^(?P<file>.+?):(?P<line>\d+):(?P<text>.*)$`)
	matchFileGroup = matchPattern.SubexpIndex("file")
	matchLineGroup = matchPattern.SubexpIndex("line")
	matchTextGroup = matchPattern.SubexpIndex("text")
)

func ListMatches(ctx context.Context, sh *shell.Shell, pattern, pathspec string) ([]Match, error) {
	lines, err := grep(ctx, sh, "-nPo", "-e", pattern, "--", pathspec)
	if err != nil {
		return nil, err
	}
	return lo.FilterMap(lines, func(line string, _ int) (Match, bool) {
		parts := matchPattern.FindStringSubmatch(line)
		if parts == nil {
			return Match{}, false
		}
		// The pattern admits only digits.
		number, _ := strconv.Atoi(parts[matchLineGroup])
		return Match{File: parts[matchFileGroup], Line: number, Text: parts[matchTextGroup]}, true
	}), nil
}

func ListMatchingFiles(
	ctx context.Context,
	sh *shell.Shell,
	text, pathspec string,
) ([]string, error) {
	return grep(ctx, sh, "-lF", "-e", text, "--", pathspec)
}

func grep(ctx context.Context, sh *shell.Shell, args ...string) ([]string, error) {
	// --no-color: color.ui=always would put escape codes in the lines that the callers parse.
	output, err := sh.Command("git", append([]string{"grep", "--no-color"}, args...)...).
		AllowExitCodes(shell.ExitSuccess, ExitGrepNoMatch).
		Read(ctx)
	if err != nil || output == "" {
		return nil, err
	}
	return strings.Split(output, "\n"), nil
}

const lookupTimeout = 30 * time.Second

var ErrInvalidCommit = errors.New("remote gave an invalid commit")

var fullCommitIDPattern = regexp.MustCompile(`^(?:[0-9a-f]{40}|[0-9a-f]{64})$`)

// FindRemoteCommit returns "" when the remote has no such ref. The commit is always a whole
// commit ID, so the caller can write it into a file.
func FindRemoteCommit(ctx context.Context, sh *shell.Shell, url, ref string) (string, error) {
	ctx, cancel := context.WithTimeout(ctx, lookupTimeout)
	defer cancel()
	refs, err := listRemoteRefs(ctx, sh, url, ref)
	if err != nil {
		return "", err
	}
	commit := resolveRef(refs, ref)
	if commit != "" && !fullCommitIDPattern.MatchString(commit) {
		return "", fmt.Errorf("%w: %s", ErrInvalidCommit, url)
	}
	return commit, nil
}

// ls-remote matches a pattern with the end of every ref name, so a request for "main" can
// also list "refs/heads/feature/main". Only the branch or tag with that exact name counts.
// For an annotated tag, the peeled entry ("^{}") names the commit, and the plain entry names
// the tag object.
func resolveRef(refs map[string]string, ref string) string {
	return cmp.Or(refs["refs/heads/"+ref], refs["refs/tags/"+ref+"^{}"], refs["refs/tags/"+ref])
}

func listRemoteRefs(
	ctx context.Context,
	sh *shell.Shell,
	url, pattern string,
) (map[string]string, error) {
	output, err := sh.Command("git", "ls-remote", "--", url, pattern).
		Env("GIT_TERMINAL_PROMPT=0").
		Read(ctx)
	if err != nil {
		return nil, err
	}
	refs := lo.FilterSliceToMap(
		slices.Collect(strings.Lines(output)),
		func(line string) (string, string, bool) {
			commit, name, found := strings.Cut(strings.TrimRight(line, "\n"), "\t")
			return name, commit, found
		},
	)
	return refs, nil
}

type DiffOptions struct {
	IsTextNewSide bool
	IsColored     bool
}

func FindDiff(
	ctx context.Context,
	sh *shell.Shell,
	dir, name, text string,
	options DiffOptions,
) (string, error) {
	color := "never"
	if options.IsColored {
		color = "always"
	}
	// An external diff program or a text filter could write the text to a file.
	args := []string{"diff", "--no-index", "--no-ext-diff", "--no-textconv", "--color=" + color}
	operands := []string{"-", name}
	if options.IsTextNewSide {
		operands = []string{name, "-"}
	}
	diff, err := sh.Command("git", append(args, append([]string{"--"}, operands...)...)...).
		Dir(dir).
		Input(text).
		Sensitive().
		AllowExitCodes(shell.ExitSuccess, ExitDiffDiffers).
		Read(ctx)
	return labelStdinSide(diff, name), err
}

var (
	ansiPattern       = regexp.MustCompile(`\x1b\[[0-9;]*m`)
	stdinLabelPattern = regexp.MustCompile(`(\w)/-(\x1b|\s|$)`)
)

// Git labels the stdin side "-". The header names the file instead, like a diff of two files.
func labelStdinSide(diff, name string) string {
	lines := strings.Split(diff, "\n")
	for i, line := range lines {
		if strings.HasPrefix(ansiPattern.ReplaceAllString(line, ""), "@@") {
			break
		}
		lines[i] = stdinLabelPattern.ReplaceAllStringFunc(line, func(label string) string {
			parts := stdinLabelPattern.FindStringSubmatch(label)
			return parts[1] + "/" + name + parts[2]
		})
	}
	return strings.Join(lines, "\n")
}
