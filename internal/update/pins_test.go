package update

import (
	"context"
	"errors"
	"os"
	"regexp"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/git"
)

func TestParsePins(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name  string
		match git.Match
		want  []pin
	}{
		{
			"a version pin",
			git.Match{
				File: "modules/a.nix",
				Line: 12,
				Text: `version = "abc"; # github:owner/repo/main`,
			},
			[]pin{
				{
					file:     "modules/a.nix",
					line:     12,
					rawValue: `"abc"`,
					owner:    "owner",
					repo:     "repo",
					ref:      "main",
				},
			},
		},
		{
			"a rev pin with a ref that has a slash",
			git.Match{File: "b.nix", Line: 3, Text: `rev = "def"; # github:o2/r2/v1.0/rc`},
			[]pin{
				{
					file:     "b.nix",
					line:     3,
					rawValue: `"def"`,
					owner:    "o2",
					repo:     "r2",
					ref:      "v1.0/rc",
				},
			},
		},
		{"text that is not a pin", git.Match{File: "c.nix", Line: 1, Text: "not a pin line"}, nil},
		{
			"a pin without a source comment",
			git.Match{File: "d.nix", Line: 1, Text: `version = "1";`},
			nil,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			got := parsePins([]git.Match{tt.match})
			if !slices.Equal(got, tt.want) {
				t.Errorf("parsePins = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestPin_Location(t *testing.T) {
	t.Parallel()
	if got := (pin{file: "modules/a.nix", line: 12}).location(); got != "modules/a.nix:12" {
		t.Errorf("location = %s", got)
	}
}

func FuzzParsePins(f *testing.F) {
	f.Add(`version = "abc"; # github:owner/repo/main`)
	f.Add(`rev = x; # github:a/b/c d`)
	f.Add("")
	f.Fuzz(func(t *testing.T, text string) {
		for _, found := range parsePins([]git.Match{{File: "f.nix", Line: 1, Text: text}}) {
			if !ownerRepoPattern.MatchString(found.owner) ||
				!ownerRepoPattern.MatchString(found.repo) ||
				found.ref == "" ||
				strings.ContainsAny(found.ref, " \t\n") {
				t.Fatalf("parsePins(%q) gave an unusable pin %+v", text, found)
			}
		}
	})
}

// The program puts the owner and the repository into a URL, so only these characters can appear.
var ownerRepoPattern = regexp.MustCompile(`^[A-Za-z0-9_.-]+$`)

func TestUpdatePins(t *testing.T) {
	moving := `version = "old"; # github:owner/moving/main`
	still := `version = "1234567890abcdef1234567890abcdef12345678"; # github:owner/still/main`
	sh, fake, nixFile := pinRepo(
		t,
		false,
		moving+"\n"+still+"\n",
		map[string]string{
			"moving": "fedcba0987654321fedcba0987654321fedcba09",
			"still":  "1234567890abcdef1234567890abcdef12345678",
		},
	)

	if err := updatePins(t.Context(), sh); err != nil {
		t.Fatal(err)
	}
	got, _ := os.ReadFile(nixFile)
	moved := `version = "fedcba0987654321fedcba0987654321fedcba09"; # github:owner/moving/main`
	want := moved + "\n" + still + "\n"
	if string(got) != want {
		t.Errorf("file =\n%s\nwant\n%s", got, want)
	}
	if !slices.Contains(fake.Messages(), "pin moved") {
		t.Errorf("the move was not logged: %q", fake.Messages())
	}
}

func TestUpdatePins_DryRun(t *testing.T) {
	text := `version = "old"; # github:owner/moving/main` + "\n"
	sh, fake, nixFile := pinRepo(
		t,
		true,
		text,
		map[string]string{"moving": "fedcba0987654321fedcba0987654321fedcba09"},
	)

	if err := updatePins(t.Context(), sh); err != nil {
		t.Fatal(err)
	}
	if got, _ := os.ReadFile(nixFile); string(got) != text {
		t.Errorf("a dry run changed the file: %s", got)
	}
	if !slices.Contains(fake.Skipped(), "rewrite pins.nix:1") {
		t.Errorf("skipped = %q", fake.Skipped())
	}
	if slices.Contains(fake.Messages(), "pin moved") ||
		!slices.Contains(fake.Messages(), "pin would move") {
		t.Errorf("a dry run must say what would move: %q", fake.Messages())
	}
}

func TestUpdatePins_InvalidCommit(t *testing.T) {
	text := `version = "old"; # github:owner/moving/main` + "\n"
	sh, fake, nixFile := pinRepo(
		t,
		false,
		text,
		map[string]string{"moving": `x"; builtins.exec [];`},
	)

	err := updatePins(t.Context(), sh)

	if !errors.Is(err, git.ErrInvalidCommit) {
		t.Errorf("err = %v, want git.ErrInvalidCommit", err)
	}
	if got, _ := os.ReadFile(nixFile); string(got) != text {
		t.Errorf("the file changed: %s", got)
	}
	if slices.Contains(fake.Messages(), "pin moved") {
		t.Errorf("logged a move that did not happen: %q", fake.Messages())
	}
}

func TestUpdatePins_Canceled(t *testing.T) {
	text := `version = "old"; # github:owner/moving/main` + "\n"
	sh, _, nixFile := pinRepo(
		t,
		false,
		text,
		map[string]string{"moving": "fedcba0987654321fedcba0987654321fedcba09"},
	)
	ctx, cancel := context.WithCancel(t.Context())
	cancel()

	if err := updatePins(ctx, sh); !errors.Is(err, context.Canceled) {
		t.Errorf("err = %v, want context.Canceled", err)
	}
	if got, _ := os.ReadFile(nixFile); string(got) != text {
		t.Errorf("the file changed after the cancel: %s", got)
	}
}

func TestUpdatePins_Refs(t *testing.T) {
	const commit = "fedcba0987654321fedcba0987654321fedcba09"
	tests := []struct {
		name        string
		ref         string
		commits     map[string]string
		wantMessage string
		wantMoved   bool
	}{
		{"a branch", "main", map[string]string{"moving": commit}, "pin moved", true},
		{"an annotated tag", "v1", map[string]string{"moving": commit}, "pin moved", true},
		{
			"a ref that the remote lacks",
			"gone",
			map[string]string{},
			"pin has no such ref, skipping",
			false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			text := `version = "old"; # github:owner/moving/` + tt.ref + "\n"
			sh, fake, nixFile := pinRepo(t, false, text, tt.commits)

			if err := updatePins(t.Context(), sh); err != nil {
				t.Fatal(err)
			}

			got, _ := os.ReadFile(nixFile)
			if moved := strings.Contains(string(got), commit); moved != tt.wantMoved {
				t.Errorf("file = %q, moved = %t, want %t", got, moved, tt.wantMoved)
			}
			if !slices.Contains(fake.Messages(), tt.wantMessage) {
				t.Errorf("messages = %q, want %q", fake.Messages(), tt.wantMessage)
			}
		})
	}
}
