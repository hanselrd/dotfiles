package git_test

import (
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

const (
	shortLength  = 6
	exitGitError = 2
	exitGitFatal = 128
)

func TestFindRepositoryRoot_FindShortHeadCommit(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("git", shelltest.Succeed("answer\n"))

	root, err := git.FindRepositoryRoot(t.Context(), sh)
	if err != nil || root != "answer" {
		t.Errorf("FindRepositoryRoot = %q, %v", root, err)
	}
	commit, err := git.FindShortHeadCommit(t.Context(), sh, shortLength)
	if err != nil || commit != "answer" {
		t.Errorf("FindShortHeadCommit = %q, %v", commit, err)
	}
	want := []string{
		"git rev-parse --show-toplevel",
		fmt.Sprintf("git rev-parse '--short=%d' HEAD", shortLength),
	}
	if got := fake.Commands(); !slices.Equal(got, want) {
		t.Errorf("commands = %q, want %q", got, want)
	}
}

func TestListMatches(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		reply   shelltest.Handler
		want    []git.Match
		wantErr bool
	}{
		{
			"each line becomes a match",
			shelltest.Succeed(
				"a.nix:12:version = \"x\"; # github:o/r/main\nb/c.nix:3:y: z\nnoise\n",
			),
			[]git.Match{
				{File: "a.nix", Line: 12, Text: `version = "x"; # github:o/r/main`},
				{File: "b/c.nix", Line: 3, Text: "y: z"},
			},
			false,
		},
		{"finding nothing is not an error", shelltest.Fail(git.ExitGrepNoMatch, ""), nil, false},
		{"any other failure is an error", shelltest.Fail(exitGitError, "bad pattern"), nil, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.NewDryRun(t)
			fake.Answer("git", tt.reply)

			got, err := git.ListMatches(t.Context(), sh, "needle", "*.nix")

			if (err != nil) != tt.wantErr || !slices.Equal(got, tt.want) {
				t.Fatalf("got %+v, %v; want %+v, error: %v", got, err, tt.want, tt.wantErr)
			}
			want := "git grep --no-color -nPo -e needle -- '*.nix'"
			if commands := fake.Commands(); !slices.Equal(commands, []string{want}) {
				t.Errorf("commands = %q, want [%s]", commands, want)
			}
		})
	}
}

func TestListMatchingFiles(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		reply   shelltest.Handler
		want    []string
		wantErr bool
	}{
		{
			"returns the files",
			shelltest.Succeed("a.nix\nb.nix\n"),
			[]string{"a.nix", "b.nix"},
			false,
		},
		{"finding nothing is not an error", shelltest.Fail(git.ExitGrepNoMatch, ""), nil, false},
		{"any other failure is an error", shelltest.Fail(exitGitError, "bad pattern"), nil, true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.NewDryRun(t)
			fake.Answer("git", tt.reply)

			got, err := git.ListMatchingFiles(t.Context(), sh, "needle", "*.nix")

			if (err != nil) != tt.wantErr || !slices.Equal(got, tt.want) {
				t.Errorf("got %q, %v; want %q, error: %v", got, err, tt.want, tt.wantErr)
			}
			want := "git grep --no-color -lF -e needle -- '*.nix'"
			if commands := fake.Commands(); !slices.Equal(commands, []string{want}) {
				t.Errorf("commands = %q, want [%s]", commands, want)
			}
		})
	}
}

func TestFindRemoteCommit(t *testing.T) {
	t.Parallel()
	const (
		mainCommit   = "2222222222222222222222222222222222222222"
		peeledCommit = "4444444444444444444444444444444444444444"
	)
	listing := "1111111111111111111111111111111111111111\trefs/heads/feature/main\n" +
		mainCommit + "\trefs/heads/main\n" +
		"3333333333333333333333333333333333333333\trefs/tags/v1\n" +
		peeledCommit + "\trefs/tags/v1^{}\n" +
		"not-a-commit\trefs/heads/broken\n"
	tests := []struct {
		name    string
		ref     string
		want    string
		wantErr error
	}{
		{"a branch, not the branch that ends in its name", "main", mainCommit, nil},
		{"the commit of an annotated tag, not the tag object", "v1", peeledCommit, nil},
		{"a missing ref", "missing", "", nil},
		{"an answer that is not a commit", "broken", "", git.ErrInvalidCommit},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("git", shelltest.Succeed(listing))

			got, err := git.FindRemoteCommit(t.Context(), sh, "https://example.com/r.git", tt.ref)

			if got != tt.want || !errors.Is(err, tt.wantErr) {
				t.Errorf("got %q, %v; want %q, %v", got, err, tt.want, tt.wantErr)
			}
			want := "git ls-remote -- https://example.com/r.git " + tt.ref
			if commands := fake.Commands(); !slices.Equal(commands, []string{want}) {
				t.Errorf("commands = %q, want [%s]", commands, want)
			}
		})
	}
}

func TestFindDiff(t *testing.T) {
	t.Parallel()
	differs := func(shelltest.Call) shelltest.Reply {
		return shelltest.Reply{Stdout: "the diff\n", ExitCode: git.ExitDiffDiffers}
	}
	tests := []struct {
		name     string
		reply    shelltest.Handler
		options  git.DiffOptions
		wantArgs string
		want     string
		wantErr  bool
	}{
		{
			"text is the old side",
			differs,
			git.DiffOptions{},
			"git diff --no-index --no-ext-diff --no-textconv --color=never -- - token",
			"the diff",
			false,
		},
		{
			"file is the old side",
			differs,
			git.DiffOptions{IsTextNewSide: true},
			"git diff --no-index --no-ext-diff --no-textconv --color=never -- token -",
			"the diff",
			false,
		},
		{
			"color",
			differs,
			git.DiffOptions{IsColored: true},
			"git diff --no-index --no-ext-diff --no-textconv --color=always -- - token",
			"the diff",
			false,
		},
		{
			"no difference",
			shelltest.Succeed(""),
			git.DiffOptions{},
			"git diff --no-index --no-ext-diff --no-textconv --color=never -- - token",
			"",
			false,
		},
		{
			"git fails",
			shelltest.Fail(exitGitFatal, "fatal"),
			git.DiffOptions{},
			"git diff --no-index --no-ext-diff --no-textconv --color=never -- - token",
			"",
			true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("git", tt.reply)

			got, err := git.FindDiff(
				t.Context(),
				sh,
				"/repo/secrets",
				"token",
				"hunter2\n",
				tt.options,
			)

			if (err != nil) != tt.wantErr || got != tt.want {
				t.Errorf("got %q, %v; want %q, error %v", got, err, tt.want, tt.wantErr)
			}
			call := fake.Calls("git")[0]
			if joined := strings.Join(call.Argv, " "); joined != tt.wantArgs {
				t.Errorf("command = %q, want %q", joined, tt.wantArgs)
			}
			if call.Stdin != "hunter2\n" || call.Dir != "/repo/secrets" {
				t.Errorf("call = %+v, want the text on stdin and the directory set", call)
			}
		})
	}
}

func TestFindDiff_NamesTheStdinSide(t *testing.T) {
	t.Parallel()
	const plain = "diff --git a/- b/sub/token\nindex 0000000..ddcd19a 100644\n" +
		"--- a/-\n+++ b/sub/token\n@@ -1 +1 @@\n--- a/- inside a hunk\n+new\n"
	const reversed = "diff --git a/sub/token b/-\n--- a/sub/token\n+++ b/-\n@@ -1 +1 @@\n-old\n"
	const colored = "\x1b[1mdiff --git a/- b/sub/token\x1b[m\n\x1b[1m--- a/-\x1b[m\n" +
		"\x1b[1m+++ b/sub/token\x1b[m\n\x1b[36m@@ -1 +1 @@\x1b[m\n"
	tests := []struct {
		name  string
		raw   string
		wants []string
		keeps []string
	}{
		{"the old side", plain, []string{
			"diff --git a/sub/token b/sub/token", "--- a/sub/token\n",
		}, []string{"--- a/- inside a hunk"}},
		{"the new side", reversed, []string{
			"diff --git a/sub/token b/sub/token", "+++ b/sub/token\n",
		}, nil},
		{"color", colored, []string{
			"\x1b[1mdiff --git a/sub/token b/sub/token\x1b[m", "\x1b[1m--- a/sub/token\x1b[m",
		}, nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("git", func(shelltest.Call) shelltest.Reply {
				return shelltest.Reply{Stdout: tt.raw, ExitCode: git.ExitDiffDiffers}
			})

			got, err := git.FindDiff(t.Context(), sh, "/repo/secrets", "sub/token", "old\n",
				git.DiffOptions{})
			if err != nil {
				t.Fatal(err)
			}
			for _, want := range append(tt.wants, tt.keeps...) {
				if !strings.Contains(got, want) {
					t.Errorf("diff = %q, want it to contain %q", got, want)
				}
			}
			if strings.Contains(strings.SplitN(got, "@@", 2)[0], "/-") {
				t.Errorf("header = %q, want no stdin label", got)
			}
		})
	}
}

func TestFindPager(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name       string
		configured shelltest.Reply
		defaultOut string
		want       string
	}{
		{
			"pager.diff names a command",
			shelltest.Reply{Stdout: "delta --navigate\n"},
			"less -s\n",
			"delta --navigate",
		},
		{"pager.diff is false", shelltest.Reply{Stdout: "false\n"}, "less -s\n", ""},
		{"pager.diff is true", shelltest.Reply{Stdout: "true\n"}, "less -s\n", "less -s"},
		{
			"pager.diff is unset",
			shelltest.Reply{ExitCode: git.ExitConfigUnset},
			"less -s\n",
			"less -s",
		},
		{"the default pager is cat", shelltest.Reply{ExitCode: git.ExitConfigUnset}, "cat\n", ""},
		{"an empty default pager", shelltest.Reply{ExitCode: git.ExitConfigUnset}, "\n", ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("git", func(call shelltest.Call) shelltest.Reply {
				if call.Argv[1] == "config" {
					return tt.configured
				}
				return shelltest.Reply{Stdout: tt.defaultOut}
			})

			got, err := git.FindPager(t.Context(), sh, "diff")

			if err != nil || got != tt.want {
				t.Errorf("FindPager = %q, %v; want %q", got, err, tt.want)
			}
			if commands := fake.Commands(); commands[0] != "git config --get pager.diff" {
				t.Errorf("commands = %q, want pager.diff first", commands)
			}
		})
	}
}
