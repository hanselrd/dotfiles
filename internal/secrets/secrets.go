// Package secrets relies on the `secrets` git filter, which keeps each plaintext file empty in git.
//
// Decrypted content stays in memory or in a file of the secrets directory. It never goes to a
// temporary directory, the log, or an error. The commands that make or take it use
// shell.Command.Sensitive, so -v does not print it.
package secrets

import (
	"fmt"
	"os"
	"path/filepath"
	"regexp"

	"github.com/hanselrd/dotfiles/internal/cli"
)

const (
	secretsDirName  = "secrets"
	rulesFileName   = "agenix-rules.nix"
	encryptedSuffix = ".age"
)

const (
	privateFileMode       os.FileMode = 0o600
	privateExecutableMode os.FileMode = 0o700
	publicFileMode        os.FileMode = 0o644

	// security: git uses this mode for a directory. The umask of the process narrows it (see
	// cmd/secrets). Every secret file inside has a private mode.
	dirMode os.FileMode = 0o755
)

var colorPattern = regexp.MustCompile(`^[a-z0-9-]+$`)

func repoRelativePath(name string) string { return filepath.Join(secretsDirName, name) }

func New() *cli.App {
	app := cli.New("secrets", "Manage the agenix secrets of this repository",
		"secrets diff",
		"secrets encrypt -y secrets/gh-token",
		"secrets decrypt",
		"secrets keygen blue",
	)
	app.AddCommand(
		"diff [FILES...]",
		"Show how the plaintext secrets differ from the encrypted ones",
		cli.AnyArgs(diff).RequirePrograms("age", "git", "nix"),
		"secrets diff",
		"secrets diff secrets/gh-token",
	)
	addApplyCommand(
		app,
		encryptOperation,
		"Encrypt changed or new plaintext secrets into .age files",
	)
	addApplyCommand(app, decryptOperation, "Decrypt .age files back to plaintext")
	app.AddCommand("keygen COLOR", "Generate a post-quantum age key pair in secrets/keys",
		cli.OneArg(keygen, requireColor).RequirePrograms("age-keygen", "git"),
		"secrets keygen blue")
	return app
}

func requireColor(color string) error {
	if !colorPattern.MatchString(color) {
		return fmt.Errorf("COLOR must match %s: %s", colorPattern, color)
	}
	return nil
}
