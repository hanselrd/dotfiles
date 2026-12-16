package nix_test

import (
	"fmt"
	"regexp"
	"slices"
	"testing"

	"github.com/hanselrd/dotfiles/internal/nix"
)

func TestParseHashMismatches(t *testing.T) {
	t.Parallel()
	buildLog := `error: hash mismatch in fixed-output derivation '/nix/store/x-go-modules.drv':
         specified: sha256-AAAA
            got:    sha256-BBBB
error: hash mismatch in fixed-output derivation '/nix/store/y.drv':
         specified: sha256-CCCC
            got:    sha256-DDDD
note: a stray got: sha256-EEEE without a specified line
`
	want := []nix.HashMismatch{{"sha256-AAAA", "sha256-BBBB"}, {"sha256-CCCC", "sha256-DDDD"}}
	if got := nix.ParseHashMismatches(buildLog); !slices.Equal(got, want) {
		t.Errorf("nix.ParseHashMismatches = %+v, want %+v", got, want)
	}
	repeated := "specified: sha256-A\n got: sha256-B\nspecified: sha256-A\n got: sha256-B\n"
	if got := nix.ParseHashMismatches(repeated); len(got) != 1 {
		t.Errorf("a pair reported twice should count once: %+v", got)
	}
	if got := nix.ParseHashMismatches("all good"); len(got) != 0 {
		t.Errorf("found mismatches in a clean log: %+v", got)
	}
}

func TestParseHashMismatches_UntrustedText(t *testing.T) {
	t.Parallel()
	for name, buildLog := range map[string]string{
		"not a hash":        "specified: sha256-AAAA\ngot: rm-rf-everything\n",
		"an unknown family": "specified: md5-AAAA\ngot: sha256-BBBB\n",
		"a path":            "specified: /etc/passwd\ngot: sha256-BBBB\n",
		"a nix expression":  "specified: sha256-AAAA\ngot: \"; builtins.exec [\"x\"]; \"\n",
	} {
		t.Run(name, func(t *testing.T) {
			t.Parallel()
			if got := nix.ParseHashMismatches(buildLog); len(got) != 0 {
				t.Errorf("accepted %q: %+v", buildLog, got)
			}
		})
	}
}

func fetchTreeLog(specifiedEscaped, expected, got string) string {
	return fmt.Sprintf(
		"error: NAR hash mismatch in input 'github:o/r/abc?narHash=%s', expected '%s' but got '%s'\n",
		specifiedEscaped,
		expected,
		got,
	)
}

func TestParseHashMismatches_FetchTree(t *testing.T) {
	t.Parallel()
	// Nix 2.34.9 puts the actual hash after "expected" and the specified hash after "got".
	realLog := "error: NAR hash mismatch in input " +
		"'github:mattpocock/skills/7dd7987c1ed67ba8703b93955830fc755546ec21" +
		"?narHash=sha256-bP71OFKDmF7CRKS2glHeLjGwFMB/%2BDvgpOgayekyYTA%3D', " +
		"expected 'sha256-XdcE8AtB1Dfo+TeKo3cHxEHLbrZ8tkifE7/4ZStBIWo=' " +
		"but got 'sha256-bP71OFKDmF7CRKS2glHeLjGwFMB/+DvgpOgayekyYTA='\n"
	want := []nix.HashMismatch{{
		Specified: "sha256-bP71OFKDmF7CRKS2glHeLjGwFMB/+DvgpOgayekyYTA=",
		Actual:    "sha256-XdcE8AtB1Dfo+TeKo3cHxEHLbrZ8tkifE7/4ZStBIWo=",
	}}
	if got := nix.ParseHashMismatches(realLog); !slices.Equal(got, want) {
		t.Errorf("nix.ParseHashMismatches = %+v, want %+v", got, want)
	}

	swapped := fetchTreeLog("sha256-OLD%3D", "sha256-OLD=", "sha256-NEW=")
	reversed := fetchTreeLog("sha256-OLD%3D", "sha256-NEW=", "sha256-OLD=")
	for _, buildLog := range []string{swapped, reversed} {
		want := []nix.HashMismatch{{Specified: "sha256-OLD=", Actual: "sha256-NEW="}}
		if got := nix.ParseHashMismatches(buildLog); !slices.Equal(got, want) {
			t.Errorf("nix.ParseHashMismatches(%q) = %+v, want %+v", buildLog, got, want)
		}
	}
}

func TestParseHashMismatches_FetchTreeUntrustedText(t *testing.T) {
	t.Parallel()
	for name, buildLog := range map[string]string{
		"narHash is not a hash":     fetchTreeLog("rm-rf", "sha256-AAAA=", "sha256-BBBB="),
		"quoted text is not a hash": fetchTreeLog("sha256-AAAA%3D", "nope", "sha256-BBBB="),
		"neither hash matches":      fetchTreeLog("sha256-AAAA%3D", "sha256-CCCC=", "sha256-DDDD="),
	} {
		t.Run(name, func(t *testing.T) {
			t.Parallel()
			if got := nix.ParseHashMismatches(buildLog); len(got) != 0 {
				t.Errorf("accepted %q: %+v", buildLog, got)
			}
		})
	}
}

func FuzzParseHashMismatches(f *testing.F) {
	f.Add("specified: sha256-AAAA\n got: sha256-BBBB\n")
	f.Add("specified: sha256-AAAA\n got: nope\n")
	f.Add("got: sha256-BBBB\nspecified: sha256-AAAA\n")
	f.Add(fetchTreeLog("sha256-AAAA%3D", "sha256-BBBB=", "sha256-AAAA="))
	f.Fuzz(func(t *testing.T, buildLog string) {
		seen := map[nix.HashMismatch]bool{}
		for _, mismatch := range nix.ParseHashMismatches(buildLog) {
			for _, hash := range []string{mismatch.Specified, mismatch.Actual} {
				if !wholeSRIHashPattern.MatchString(hash) {
					t.Fatalf("accepted %q, which is not a hash, from %q", hash, buildLog)
				}
			}
			if seen[mismatch] {
				t.Fatalf("reported %+v twice from %q", mismatch, buildLog)
			}
			seen[mismatch] = true
		}
	})
}

// wholeSRIHashPattern matches a whole value. It does not share code with the parser, so the
// test does not trust the parser to check itself.
var wholeSRIHashPattern = regexp.MustCompile(`^sha(?:256|512)-[A-Za-z0-9+/]+=*$`)
