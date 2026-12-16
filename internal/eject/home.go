package eject

import (
	"context"
	"fmt"
	"path/filepath"

	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell"
)

const profileLinkName = ".nix-profile"

type homeClosure struct {
	activationPackage string
	currentProfile    string
	storePaths        []string
}

// buildHomeClosure runs under --dry-run too, because the plan needs the store paths.
func buildHomeClosure(
	ctx context.Context,
	sh *shell.Shell,
	userHome, homeConfig string,
) (homeClosure, error) {
	activationPackage, err := nix.Build(ctx, sh, nix.HomeInstallable(homeConfig))
	if err != nil {
		return homeClosure{}, err
	}
	currentProfile, err := resolveProfile(userHome)
	if err != nil {
		return homeClosure{}, err
	}
	storePaths, err := nix.ListClosure(ctx, sh, activationPackage, currentProfile)
	if err != nil {
		return homeClosure{}, err
	}
	return homeClosure{
		activationPackage: activationPackage,
		currentProfile:    currentProfile,
		storePaths:        storePaths,
	}, nil
}

func resolveProfile(userHome string) (string, error) {
	profile, err := filepath.EvalSymlinks(filepath.Join(userHome, profileLinkName))
	if err != nil {
		return "", fmt.Errorf("resolving ~/.nix-profile: %w", err)
	}
	return profile, nil
}

func installHome(
	ctx context.Context,
	sh *shell.Shell,
	userHome string,
	relocation relocation,
	closure homeClosure,
) error {
	if err := copyHomeFiles(
		ctx,
		sh,
		userHome,
		relocation.relocate(closure.activationPackage),
	); err != nil {
		return err
	}
	return linkProfile(ctx, sh, userHome, relocation.relocate(closure.currentProfile))
}

func copyHomeFiles(ctx context.Context, sh *shell.Shell, userHome, activationPackage string) error {
	return sh.Command("cp", "-a", "--", activationPackage+"/home-files/.", userHome+"/").Run(ctx)
}

func linkProfile(ctx context.Context, sh *shell.Shell, userHome, profile string) error {
	return sh.Command("ln", "-snf", "--", profile, filepath.Join(userHome, profileLinkName)).
		Run(ctx)
}
