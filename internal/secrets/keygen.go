package secrets

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"slices"
	"strings"

	"github.com/hanselrd/dotfiles/internal/shell"
)

var generateKeyArgs = []string{"-pq"}

func keygen(ctx context.Context, sh *shell.Shell, color string) error {
	secretsDir, err := findSecretsDir(ctx, sh)
	if err != nil {
		return err
	}
	privateName, publicName := privateKeyName(color), publicKeyName(color)
	description := fmt.Sprintf(
		"create %s and %s",
		repoRelativePath(privateName),
		repoRelativePath(publicName),
	)
	equivalent := strings.Join([]string{
		sh.Command("age-keygen", slices.Concat(generateKeyArgs, []string{"-o", privateName})...).
			Dir(secretsDir).
			String(),
		sh.Command("age-keygen", "-y", "-o", publicName, privateName).Dir(secretsDir).String(),
	}, " && ")

	root, err := openSecretsRoot(secretsDir)
	if errors.Is(err, fs.ErrNotExist) && sh.IsDryRun() {
		// A missing directory holds no key, so the dry run needs no further check.
		sh.ShouldProceed(ctx, description, "command", equivalent)
		return nil
	}
	if err != nil {
		return err
	}
	defer root.Close()

	// This check only gives an early message. The writes below refuse to replace a file, so a
	// file that appears after the check stays safe.
	if err := requireNoKeyPair(root, color, privateName, publicName); err != nil {
		return err
	}
	if !sh.ShouldProceed(ctx, description, "command", equivalent) {
		return nil
	}

	privateKey, publicKey, err := generateKeyPair(ctx, sh)
	if err != nil {
		return err
	}
	if err := writeKeyPair(root, privateName, publicName, privateKey, publicKey); err != nil {
		return err
	}

	sh.Logger().InfoContext(ctx, "created private key",
		"path", repoRelativePath(privateName), "mode", privateFileMode)
	sh.Logger().InfoContext(ctx, "created public key", "path", repoRelativePath(publicName))
	sh.Logger().InfoContext(ctx,
		"next: add the key to "+repoRelativePath(rulesFileName)+", then agenix -r", "color", color)
	return nil
}

// The empty private key lets the next try start (see requireNoKeyPair).
func writeKeyPair(root *os.Root, privateName, publicName, privateKey, publicKey string) error {
	if err := root.MkdirAll(keysDirName, dirMode); err != nil {
		return fmt.Errorf("creating the directory: %w", err)
	}
	if err := writePrivateKey(root, privateName, []byte(privateKey+"\n")); err != nil {
		return fmt.Errorf("writing %s: %w", privateName, err)
	}
	if err := writePublicKey(root, publicName, []byte(publicKey+"\n")); err != nil {
		err = fmt.Errorf("writing %s: %w", publicName, err)
		if undoErr := truncatePrivateKey(root, privateName); undoErr != nil {
			err = errors.Join(err, fmt.Errorf("emptying %s: %w", privateName, undoErr))
		}
		return err
	}
	return nil
}

func requireNoKeyPair(root *os.Root, color, privateName, publicName string) error {
	_, hasPublic, err := findRegularFile(root, publicName)
	if err != nil {
		return err
	}
	if hasPublic || isNonEmptyFile(root, privateName) {
		return fmt.Errorf("%w: %s", errKeyPairExists, color)
	}
	return nil
}

// generateKeyPair keeps both keys in memory, so a key that is not post-quantum never reaches
// a file.
func generateKeyPair(
	ctx context.Context,
	sh *shell.Shell,
) (privateKey, publicKey string, err error) {
	privateKey, err = sh.Command("age-keygen", generateKeyArgs...).Sensitive().Read(ctx)
	if err != nil {
		return "", "", fmt.Errorf("generating the key: %w", err)
	}
	if !isPostQuantumIdentity(privateKey) {
		return "", "", fmt.Errorf("generating the key: %w", errNotPostQuantum)
	}
	publicKey, err = sh.Command("age-keygen", "-y").
		Input(privateKey + "\n").
		Sensitive().
		Read(ctx)
	if err != nil {
		return "", "", fmt.Errorf("deriving the public key: %w", err)
	}
	if !isPostQuantumRecipient(publicKey) {
		return "", "", fmt.Errorf("deriving the public key: %w", errNotPostQuantum)
	}
	return privateKey, publicKey, nil
}
