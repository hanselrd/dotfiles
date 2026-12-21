package nix

import (
	"context"
	"encoding/json"
	"fmt"
	"slices"
	"strconv"
	"strings"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	StoreDir = "/nix/store/"

	StoreHashLength = 32

	homeConfigurations = "homeConfigurations"

	ExitHashMismatch = 102
)

func eval[T any](ctx context.Context, sh *shell.Shell, args ...string) (T, error) {
	var value T
	output, err := sh.Command("nix", slices.Concat([]string{"eval", "--json"}, args)...).Read(ctx)
	if err != nil {
		return value, err
	}
	if err := json.Unmarshal([]byte(output), &value); err != nil {
		return value, fmt.Errorf("decoding the output of nix eval: %w", err)
	}
	return value, nil
}

func LoadFile[T any](ctx context.Context, sh *shell.Shell, file string) (T, error) {
	return eval[T](ctx, sh, "--file", file)
}

// ListAttrNames takes the arguments of `nix eval` that select an attribute set, for example
// ".#homeConfigurations" or "--file", "rules.nix".
func ListAttrNames(ctx context.Context, sh *shell.Shell, args ...string) ([]string, error) {
	return eval[[]string](
		ctx,
		sh,
		slices.Concat(args, []string{"--apply", "builtins.attrNames"})...,
	)
}

func HomeInstallable(name string) string {
	return installable(homeConfigurations, name, "activationPackage")
}

func ListHomeConfigs(ctx context.Context, sh *shell.Shell) ([]string, error) {
	return ListAttrNames(ctx, sh, ".#"+homeConfigurations)
}

// Build runs also under --dry-run. It adds to the Nix store and changes nothing else.
func Build(ctx context.Context, sh *shell.Shell, target string) (string, error) {
	return sh.Command("nix", "build", "--impure", "--no-link", "--print-out-paths", target).
		Read(ctx)
}

func ListClosure(ctx context.Context, sh *shell.Shell, storePaths ...string) ([]string, error) {
	listing, err := sh.Command("nix-store", slices.Concat([]string{"-qR"}, storePaths)...).Read(ctx)
	if err != nil {
		return nil, err
	}
	return strings.Fields(listing), nil
}

// A Nix string interpolates "${", and Go quoting does not escape "$".
func installable(flakeOutput, name, attr string) string {
	quoted := strings.ReplaceAll(strconv.Quote(name), "$", `\$`)
	return fmt.Sprintf(".#%s.%s.%s", flakeOutput, quoted, attr)
}

type configKind struct {
	flakeOutput       string
	nixpkgsSystemAttr string
	buildAttr         string
}

var configKinds = []configKind{
	{
		flakeOutput:       "nixosConfigurations",
		nixpkgsSystemAttr: "hostPlatform.system",
		buildAttr:         "config.system.build.toplevel",
	},
	{
		flakeOutput:       "darwinConfigurations",
		nixpkgsSystemAttr: "hostPlatform.system",
		buildAttr:         "system",
	},
	{
		flakeOutput:       homeConfigurations,
		nixpkgsSystemAttr: "system",
		buildAttr:         "activationPackage",
	},
}

func supportedConfigsExpr() string {
	fields := lo.Map(configKinds, func(kind configKind, _ int) string {
		return fmt.Sprintf(
			"%[1]s = supported (flake.%[1]s or {}) (configuration: configuration.config.nixpkgs.%[2]s);",
			kind.flakeOutput,
			kind.nixpkgsSystemAttr,
		)
	})
	return "let flake = builtins.getFlake (builtins.toString ./.); " +
		"supported = configurations: system: builtins.filter " +
		"(name: system (builtins.getAttr name configurations) == builtins.currentSystem) " +
		"(builtins.attrNames configurations); " +
		"in { " + strings.Join(fields, " ") + " }"
}

func ListSupportedInstallables(ctx context.Context, sh *shell.Shell) ([]string, error) {
	namesByOutput, err := eval[map[string][]string](ctx, sh,
		"--impure", "--expr", supportedConfigsExpr())
	if err != nil {
		return nil, fmt.Errorf("listing the configurations: %w", err)
	}
	return lo.FlatMap(configKinds, func(kind configKind, _ int) []string {
		return lo.Map(namesByOutput[kind.flakeOutput], func(name string, _ int) string {
			return installable(kind.flakeOutput, name, kind.buildAttr)
		})
	}), nil
}
