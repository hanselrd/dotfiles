package eject

import (
	"fmt"
	"slices"
	"strings"
	"testing"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func testRelocation(t *testing.T) relocation {
	t.Helper()
	reloc, err := newRelocation("/opt/nix/_/pinned")
	if err != nil {
		t.Fatal(err)
	}
	return reloc
}

func TestNewRelocation(t *testing.T) {
	t.Parallel()
	lengthRange := fmt.Sprintf("between %d and %d", minPrefixLength, maxPrefixLength)
	tests := []struct {
		name    string
		output  string
		wantErr string
	}{
		{"shortest", "/" + strings.Repeat("x", minPrefixLength-1), ""},
		{"longest", "/" + strings.Repeat("x", maxPrefixLength-1), ""},
		{"relative", "relative/path", "absolute"},
		{"too short", "/nix", lengthRange},
		{"too long", "/" + strings.Repeat("x", maxPrefixLength), lengthRange},
		{"trailing slash", "/opt/nix/_/pinned/", "end with a slash"},
		{"spaces", "/opt/my files/xxxx", "can contain only"},
		{"sed delimiter", "/opt/xxx@xxxxxxxxx", "can contain only"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			_, err := newRelocation(tt.output)
			switch {
			case tt.wantErr == "" && err != nil:
				t.Errorf("unexpected error: %v", err)
			case tt.wantErr != "" && (err == nil || !strings.Contains(err.Error(), tt.wantErr)):
				t.Errorf("err = %v, want one containing %q", err, tt.wantErr)
			}
		})
	}
}

func TestRelocation_Expressions(t *testing.T) {
	t.Parallel()
	reloc, _ := newRelocation("/opt/nix/_/pinned")
	tests := []struct {
		name string
		got  string
		want string
	}{
		{"the sed script", reloc.sedScript(), "s@/nix/store/[0-9a-z]{7}@/opt/nix/_/pinned/@g"},
		{
			"the tar transform",
			reloc.tarTransform(),
			"s@/nix/store/[0-9a-z]{7}@/opt/nix/_/pinned/@x",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if tt.got != tt.want {
				t.Errorf("got %s, want %s", tt.got, tt.want)
			}
		})
	}
}

func TestRelocation_Relocate(t *testing.T) {
	t.Parallel()
	reloc, err := newRelocation("/home/me/.nix/_/abc123")
	if err != nil {
		t.Fatal(err)
	}
	original := "/nix/store/0123456789abcdefghijklmnopqrstuv-hello-1.0/bin/hello"
	moved := reloc.relocate(original)

	if want := "/home/me/.nix/_/abc123/cdefghijklmnopqrstuv-hello-1.0/bin/hello"; moved != want {
		t.Errorf("relocate = %s, want %s", moved, want)
	}
	if len(moved) != len(original) {
		t.Errorf("length changed from %d to %d: %s", len(original), len(moved), moved)
	}
	for _, outside := range []string{"/usr/bin/env", "/nix/store/short"} {
		if got := reloc.relocate(outside); got != outside {
			t.Errorf("a path that is no store path changed: %s", got)
		}
	}
}

func FuzzRelocation_Relocate(f *testing.F) {
	f.Add("/nix/store/0123456789abcdfghijklmnpqrsvwxyz-hello-1.0")
	f.Add("/nix/store/short")
	f.Add("/usr/bin/env")
	f.Add("")
	reloc, err := newRelocation("/opt/nix/_/pinned")
	if err != nil {
		f.Fatal(err)
	}
	f.Fuzz(func(t *testing.T, path string) {
		got := reloc.relocate(path)
		if !strings.HasPrefix(path, nix.StoreDir) {
			if got != path {
				t.Fatalf("relocate(%q) = %q, but it is not a store path", path, got)
			}
			return
		}
		if len(got) != len(path) && got != path {
			t.Fatalf("relocate(%q) = %q changed the length", path, got)
		}
		if got != path && !strings.HasPrefix(got, reloc.prefix+"/") {
			t.Fatalf("relocate(%q) = %q does not start with the prefix", path, got)
		}
	})
}

func TestCopyClosure_Chunks(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("tar", shelltest.Succeed(""))

	storePaths := lo.Times(2*pathsPerTar+1, func(i int) string {
		return "/nix/store/path" + string(rune('a'+i%26))
	})
	if err := copyClosure(t.Context(), sh, testRelocation(t), storePaths); err != nil {
		t.Fatal(err)
	}
	var copied []string
	for _, call := range fake.Calls("tar") {
		if call.Argv[1] == "-cPf" {
			copied = append(copied, call.Argv[slices.Index(call.Argv, "--")+1:]...)
		}
	}
	slices.Sort(copied)
	want := slices.Sorted(slices.Values(storePaths))
	if !slices.Equal(copied, want) {
		t.Errorf("tar copied %d paths, want each of the %d paths once", len(copied), len(want))
	}
}

func TestCopyClosure_DryRun(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	reloc := testRelocation(t)

	if err := copyClosure(t.Context(), sh, reloc, []string{"/nix/store/x"}); err != nil {
		t.Fatal(err)
	}
	if err := rewriteReferences(t.Context(), sh, reloc,
		[]string{"/opt/nix/_/pinned/a", "/opt/nix/_/pinned/b"}); err != nil {
		t.Fatal(err)
	}
	want := []string{
		"copy 1 store paths into /opt/nix/_/pinned",
		"LC_ALL=C tar -cPf - --hard-dereference --mode=u+w " +
			"--transform='s@/nix/store/[0-9a-z]{7}@/opt/nix/_/pinned/@x' -- /nix/store/x" +
			" | LC_ALL=C tar -xPf -",
		"rewrite /nix/store references in 2 relocated store paths",
	}
	if got := fake.Skipped(); !slices.Equal(got, want) {
		t.Errorf("skipped = %q, want %q", got, want)
	}
	if commands := fake.Commands(); len(commands) != 0 {
		t.Errorf("a dry run ran %q", commands)
	}
}

func TestRewriteReferences_Batches(t *testing.T) {
	t.Parallel()
	files := lo.Times(
		2*filesPerSed+2,
		func(i int) string { return "/out/file" + strings.Repeat("x", i) },
	)
	sh, fake := shelltest.New(t)
	fake.Answer("grep", shelltest.Succeed(strings.Join(files, "\x00")+"\x00"))
	fake.Answer("sed", shelltest.Succeed(""))

	if err := rewriteReferences(t.Context(), sh, testRelocation(t),
		[]string{"/opt/nix/_/pinned/x"}); err != nil {
		t.Fatal(err)
	}
	var rewritten []string
	for _, call := range fake.Calls("sed") {
		rewritten = append(rewritten, call.Argv[slices.Index(call.Argv, "--")+1:]...)
	}
	slices.Sort(rewritten)
	if want := slices.Sorted(slices.Values(files)); !slices.Equal(rewritten, want) {
		t.Errorf("sed rewrote %d files, want each of the %d files once", len(rewritten), len(want))
	}
}

func TestRewriteReferences_NoPaths(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)

	if err := rewriteReferences(t.Context(), sh, testRelocation(t), nil); err != nil {
		t.Fatal(err)
	}
	if commands := fake.Commands(); len(commands) != 0 {
		t.Errorf("ran %q although there was nothing to search", commands)
	}
}
