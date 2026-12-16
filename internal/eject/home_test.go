package eject

import (
	"os"
	"path/filepath"
	"slices"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestBuildHomeClosure(t *testing.T) {
	t.Parallel()
	home := t.TempDir()
	profile := filepath.Join(home, "profile")
	if err := os.Mkdir(profile, privateDirMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(profile, filepath.Join(home, ".nix-profile")); err != nil {
		t.Fatal(err)
	}
	resolved, _ := filepath.EvalSymlinks(profile)
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed(homeStorePath+"\n"))
	fake.Answer("nix-store", shelltest.Succeed(homeStorePath+"\n"+resolved+"\n"))

	got, err := buildHomeClosure(t.Context(), sh, home, "me@box")

	want := homeClosure{
		activationPackage: homeStorePath,
		currentProfile:    resolved,
		storePaths:        []string{homeStorePath, resolved},
	}
	if err != nil || got.activationPackage != want.activationPackage ||
		got.currentProfile != want.currentProfile ||
		!slices.Equal(got.storePaths, want.storePaths) {
		t.Errorf("got %+v, %v; want %+v", got, err, want)
	}
}

func TestBuildHomeClosure_NoProfile(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("nix", shelltest.Succeed(homeStorePath+"\n"))

	_, err := buildHomeClosure(t.Context(), sh, t.TempDir(), "me@box")

	if err == nil {
		t.Fatal("want an error for a home without ~/.nix-profile")
	}
	if calls := fake.Calls("nix-store"); len(calls) != 0 {
		t.Errorf("it listed a closure without a profile: %+v", calls)
	}
}

func TestInstallHome(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("cp", shelltest.Succeed(""))
	fake.Answer("ln", shelltest.Succeed(""))
	closure := homeClosure{
		activationPackage: "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-home",
		currentProfile:    "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-profile",
	}

	err := installHome(t.Context(), sh, "/home/me", testRelocation(t), closure)
	if err != nil {
		t.Fatal(err)
	}
	want := []string{
		"cp -a -- /opt/nix/_/pinned/789abcdfghijklmnpqrsvwxyz-home/home-files/. /home/me/",
		"ln -snf -- /opt/nix/_/pinned/789abcdfghijklmnpqrsvwxyz-profile /home/me/.nix-profile",
	}
	if got := fake.Commands(); !slices.Equal(got, want) {
		t.Errorf("commands =\n%q\nwant\n%q", got, want)
	}
}
