package nix_test

import (
	"reflect"
	"slices"
	"strings"
	"testing"

	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestListAttrNames(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed(`["x","y"]`))

	got, err := nix.ListAttrNames(t.Context(), sh, "--file", "rules.nix")
	if err != nil {
		t.Fatal(err)
	}
	if want := []string{"x", "y"}; !slices.Equal(got, want) {
		t.Errorf("got %q, want %q", got, want)
	}
	want := "nix eval --json --file rules.nix --apply builtins.attrNames"
	if commands := fake.Commands(); !slices.Equal(commands, []string{want}) {
		t.Errorf("commands = %q, want [%s]", commands, want)
	}
}

func TestListAttrNames_BadJSON(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.New(t)
	fake.Answer("nix", shelltest.Succeed("not json"))

	_, err := nix.ListAttrNames(t.Context(), sh, ".#thing")
	if err == nil || !strings.Contains(err.Error(), "decoding") {
		t.Errorf("err = %v, want a decoding error", err)
	}
}

func TestListSupportedInstallables(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer(
		"nix",
		shelltest.Succeed(`{"nixosConfigurations":["a"],"homeConfigurations":["b@c"]}`),
	)

	got, err := nix.ListSupportedInstallables(t.Context(), sh)
	if err != nil {
		t.Fatal(err)
	}
	want := []string{
		`.#nixosConfigurations."a".config.system.build.toplevel`,
		`.#homeConfigurations."b@c".activationPackage`,
	}
	if !slices.Equal(got, want) {
		t.Errorf("got %q, want %q", got, want)
	}
	expr := strings.Join(fake.Calls("nix")[0].Argv, " ")
	for _, part := range []string{
		"nixosConfigurations = supported (flake.nixosConfigurations or {})",
		"configuration.config.nixpkgs.hostPlatform.system",
		"homeConfigurations = supported (flake.homeConfigurations or {})",
		"configuration.config.nixpkgs.system",
		"builtins.currentSystem",
	} {
		if !strings.Contains(expr, part) {
			t.Errorf("expression lacks %q:\n%s", part, expr)
		}
	}
}

func TestLoadFile(t *testing.T) {
	t.Parallel()
	type rule struct {
		PublicKeys []string `json:"publicKeys"`
		Armor      bool     `json:"armor"`
	}
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed(`{"a.age":{"publicKeys":["k1","k2"],"armor":true}}`))

	got, err := nix.LoadFile[map[string]rule](t.Context(), sh, "rules.nix")
	if err != nil {
		t.Fatal(err)
	}
	if want := (rule{PublicKeys: []string{"k1", "k2"}, Armor: true}); !reflect.DeepEqual(
		got["a.age"],
		want,
	) {
		t.Errorf("got %+v, want %+v", got["a.age"], want)
	}
	if want := []string{"nix eval --json --file rules.nix"}; !slices.Equal(fake.Commands(), want) {
		t.Errorf("commands = %q, want %q", fake.Commands(), want)
	}
}

func TestHomeInstallable(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name  string
		input string
		want  string
	}{
		{
			"plain name",
			"delacruz@infinity",
			`.#homeConfigurations."delacruz@infinity".activationPackage`,
		},
		{"antiquotation", "${evil}", `.#homeConfigurations."\${evil}".activationPackage`},
		{"quote", `a"b`, `.#homeConfigurations."a\"b".activationPackage`},
		{"backslash", `a\b`, `.#homeConfigurations."a\\b".activationPackage`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			if got := nix.HomeInstallable(tt.input); got != tt.want {
				t.Errorf("got %s, want %s", got, tt.want)
			}
		})
	}
}

func TestListHomeConfigs(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed(`["me@box","you@box"]`))

	got, err := nix.ListHomeConfigs(t.Context(), sh)

	if err != nil || !slices.Equal(got, []string{"me@box", "you@box"}) {
		t.Errorf("got %q, %v", got, err)
	}
	want := []string{"nix eval --json '.#homeConfigurations' --apply builtins.attrNames"}
	if got := fake.Commands(); !slices.Equal(got, want) {
		t.Errorf("commands = %q, want %q", got, want)
	}
}

func TestBuild(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix", shelltest.Succeed("/nix/store/aaa-home\n"))

	got, err := nix.Build(t.Context(), sh, ".#x")

	if err != nil || got != "/nix/store/aaa-home" {
		t.Errorf("got %q, %v", got, err)
	}
	want := []string{"nix build --impure --no-link --print-out-paths '.#x'"}
	if got := fake.Commands(); !slices.Equal(got, want) {
		t.Errorf("commands = %q, want %q", got, want)
	}
}

func TestListClosure(t *testing.T) {
	t.Parallel()
	sh, fake := shelltest.NewDryRun(t)
	fake.Answer("nix-store", shelltest.Succeed("/nix/store/a\n/nix/store/b\n"))

	got, err := nix.ListClosure(t.Context(), sh, "/nix/store/a", "/nix/store/c")

	if err != nil || !slices.Equal(got, []string{"/nix/store/a", "/nix/store/b"}) {
		t.Errorf("got %q, %v", got, err)
	}
	want := []string{"nix-store -qR /nix/store/a /nix/store/c"}
	if got := fake.Commands(); !slices.Equal(got, want) {
		t.Errorf("commands = %q, want %q", got, want)
	}
}
