package secrets

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/cli"
	"github.com/hanselrd/dotfiles/internal/git"
	"github.com/hanselrd/dotfiles/internal/shell"
)

var errNotManaged = errors.New("not a managed secret")

// Secret names are relative to secretsDir.
type workspace struct {
	secretsDir string
	// Go file access goes through root, so no link leaves secretsDir.
	root        *os.Root
	workingDir  string
	rules       map[string]rule
	privateKeys []string
}

func (w workspace) managedNames() []string { return slices.Sorted(maps.Keys(w.rules)) }

func (w workspace) close() error { return w.root.Close() }

func encryptedName(name string) string { return name + encryptedSuffix }

func (w workspace) privateKeyArgs() []string {
	return lo.FlatMap(w.privateKeys, func(file string, _ int) []string {
		return []string{"-i", file}
	})
}

func openSecretsRoot(secretsDir string) (*os.Root, error) {
	root, err := os.OpenRoot(secretsDir)
	if err != nil {
		return nil, fmt.Errorf("opening the secrets directory: %w", err)
	}
	return root, nil
}

func findSecretsDir(ctx context.Context, sh *shell.Shell) (string, error) {
	root, err := git.FindRepositoryRoot(ctx, sh)
	if err != nil {
		return "", err
	}
	return filepath.Join(root, secretsDirName), nil
}

// The caller must close the workspace.
func loadWorkspace(ctx context.Context, sh *shell.Shell) (loaded workspace, err error) {
	secretsDir, err := findSecretsDir(ctx, sh)
	if err != nil {
		return workspace{}, err
	}
	root, err := openSecretsRoot(secretsDir)
	if err != nil {
		return workspace{}, err
	}
	defer func() {
		if err != nil {
			err = errors.Join(err, root.Close())
		}
	}()

	privateKeys, err := listNonEmptyPrivateKeys(root)
	if err != nil {
		return workspace{}, err
	}
	if len(privateKeys) == 0 {
		return workspace{}, fmt.Errorf(
			"no private keys in %s: the program skips empty placeholders",
			filepath.Join(secretsDirName, keysDirName, "*"+privateKeySuffix),
		)
	}
	workingDir, err := os.Getwd()
	if err != nil {
		return workspace{}, fmt.Errorf("finding the working directory: %w", err)
	}
	rules, err := loadRules(ctx, sh, secretsDir)
	if err != nil {
		return workspace{}, err
	}
	return workspace{
		secretsDir:  secretsDir,
		root:        root,
		workingDir:  workingDir,
		rules:       rules,
		privateKeys: privateKeys,
	}, nil
}

func (w workspace) resolveNames(args []string) ([]string, error) {
	if len(args) == 0 {
		return w.managedNames(), nil
	}
	names, err := lo.MapErr(
		args,
		func(arg string, _ int) (string, error) { return w.resolveName(arg) },
	)
	return lo.Uniq(names), err
}

// resolveName accepts a path relative to the working directory, or a name relative to
// secrets/. The argument can name the plaintext file or the .age file.
func (w workspace) resolveName(arg string) (string, error) {
	path := arg
	if !filepath.IsAbs(path) {
		path = filepath.Join(w.workingDir, path)
	}
	path = resolvePath(path)
	name := path
	if relative, err := filepath.Rel(w.secretsDir, path); err == nil {
		name = strings.TrimSuffix(relative, encryptedSuffix)
	}
	if _, isManaged := w.rules[name]; isManaged {
		return name, nil
	}
	name = strings.TrimSuffix(arg, encryptedSuffix)
	if _, isManaged := w.rules[name]; !isManaged {
		return "", &cli.UsageError{Err: fmt.Errorf("%w: %s", errNotManaged, arg)}
	}
	return name, nil
}

// resolvePath follows the links of the directory when the file does not exist yet. An example
// is a plaintext secret that the program did not decrypt.
func resolvePath(path string) string {
	if resolved, err := filepath.EvalSymlinks(path); err == nil {
		return resolved
	}
	if dir, err := filepath.EvalSymlinks(filepath.Dir(path)); err == nil {
		return filepath.Join(dir, filepath.Base(path))
	}
	return path
}
