package secrets

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"

	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/shell"
)

var errNotLocal = errors.New("name leaves the secrets directory")

type rule struct {
	publicKeys []string
	isArmored  bool
}

func loadRules(ctx context.Context, sh *shell.Shell, secretsDir string) (map[string]rule, error) {
	type ruleFile map[string]struct {
		PublicKeys []string `json:"publicKeys"`
		Armor      bool     `json:"armor"`
	}
	file, err := nix.LoadFile[ruleFile](ctx, sh, filepath.Join(secretsDir, rulesFileName))
	if err != nil {
		return nil, fmt.Errorf("loading the rules: %w", err)
	}
	rules := make(map[string]rule, len(file))
	for fileName, entry := range file {
		name := strings.TrimSuffix(fileName, encryptedSuffix)
		if !filepath.IsLocal(name) {
			return nil, fmt.Errorf("%w: %s", errNotLocal, name)
		}
		for _, publicKey := range entry.PublicKeys {
			if !strings.HasPrefix(publicKey, postQuantumRecipientPrefix) {
				return nil, fmt.Errorf("%w: a recipient of %s", errNotPostQuantum, name)
			}
		}
		rules[name] = rule{publicKeys: entry.PublicKeys, isArmored: entry.Armor}
	}
	return rules, nil
}
