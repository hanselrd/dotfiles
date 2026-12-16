package eject

import (
	"context"
	"fmt"
	"regexp"
	"slices"
	"strings"

	"github.com/samber/lo"

	"github.com/hanselrd/dotfiles/internal/nix"
	"github.com/hanselrd/dotfiles/internal/parallel"
	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	pathsPerTar = 16
	filesPerSed = 64

	exitGrepNoMatch = shell.ExitFailure

	// With this locale, tar, sed and grep read binary files as plain bytes.
	cLocaleEnv = "LC_ALL=C"

	// Eight hash characters stay, so two store paths with the same name stay distinct.
	minKeptHashLength = 8

	maxReplacedHashLength = nix.StoreHashLength - minKeptHashLength

	// "<prefix>/" replaces "/nix/store/" plus 1 to maxReplacedHashLength hash characters.
	minPrefixLength = len(nix.StoreDir)
	maxPrefixLength = len(nix.StoreDir) + maxReplacedHashLength - 1
)

// The prefix goes into sed and tar expressions that use @ as the delimiter.
var safePrefixPattern = regexp.MustCompile(`^[A-Za-z0-9._+/-]+$`)

type relocation struct {
	prefix             string
	replacedHashLength int
}

func newRelocation(prefix string) (relocation, error) {
	if !strings.HasPrefix(prefix, "/") {
		return relocation{}, fmt.Errorf("--output must be an absolute path: %s", prefix)
	}
	if strings.HasSuffix(prefix, "/") {
		return relocation{}, fmt.Errorf("--output must not end with a slash: %s", prefix)
	}
	if !safePrefixPattern.MatchString(prefix) {
		return relocation{}, fmt.Errorf(
			"--output can contain only letters, digits and . _ + - /: %s",
			prefix,
		)
	}
	if len(prefix) < minPrefixLength || len(prefix) > maxPrefixLength {
		return relocation{}, fmt.Errorf("--output must be between %d and %d characters long: %s",
			minPrefixLength, maxPrefixLength, prefix)
	}
	replacedHashLength := len(prefix+"/") - len(nix.StoreDir)
	return relocation{prefix: prefix, replacedHashLength: replacedHashLength}, nil
}

func (r relocation) unflaggedSubstitution() string {
	return fmt.Sprintf("s@%s[0-9a-z]{%d}@%s/@", nix.StoreDir, r.replacedHashLength, r.prefix)
}

func (r relocation) sedScript() string { return r.unflaggedSubstitution() + "g" }

// The x flag selects extended regular expressions, as sed -E does.
func (r relocation) tarTransform() string { return r.unflaggedSubstitution() + "x" }

func (r relocation) relocate(path string) string {
	hashAndName, ok := strings.CutPrefix(path, nix.StoreDir)
	if !ok || len(hashAndName) < r.replacedHashLength {
		return path
	}
	return r.prefix + "/" + hashAndName[r.replacedHashLength:]
}

func copyClosure(
	ctx context.Context,
	sh *shell.Shell,
	relocation relocation,
	storePaths []string,
) error {
	if len(storePaths) == 0 {
		return nil
	}
	description := fmt.Sprintf("copy %d store paths into %s", len(storePaths), relocation.prefix)
	// Under --dry-run, ShouldProceed shows the count, and the pipelines show their commands.
	if sh.ShouldProceed(ctx, description) {
		sh.Logger().InfoContext(ctx, "copying store paths",
			"count", len(storePaths), "into", relocation.prefix)
	}

	return parallel.Each(ctx, lo.Chunk(storePaths, pathsPerTar),
		func(ctx context.Context, paths []string) error {
			tarArgs := slices.Concat([]string{
				"-cPf",
				"-",
				"--hard-dereference",
				"--mode=u+w",
				"--transform=" + relocation.tarTransform(),
				"--",
			}, paths)
			return sh.Pipeline(
				sh.Command("tar", tarArgs...).Env(cLocaleEnv),
				sh.Command("tar", "-xPf", "-").Env(cLocaleEnv),
			).Quiet().Run(ctx)
		})
}

func rewriteReferences(
	ctx context.Context,
	sh *shell.Shell,
	relocation relocation,
	relocated []string,
) error {
	// grep -r without paths searches the working directory.
	if len(relocated) == 0 {
		return nil
	}
	description := fmt.Sprintf(
		"rewrite /nix/store references in %d relocated store paths",
		len(relocated),
	)
	if !sh.ShouldProceed(ctx, description) {
		return nil
	}
	files, err := listReferringFiles(ctx, sh, relocated)
	if err != nil {
		return err
	}
	sh.Logger().InfoContext(ctx, "rewriting references", "count", len(files))
	return rewriteFiles(ctx, sh, relocation, files)
}

func listReferringFiles(ctx context.Context, sh *shell.Shell, paths []string) ([]string, error) {
	grepArgs := slices.Concat([]string{"-rlZF", "--", nix.StoreDir}, paths)
	listing, err := sh.Command("grep", grepArgs...).
		Env(cLocaleEnv).
		AllowExitCodes(shell.ExitSuccess, exitGrepNoMatch).
		Read(ctx)
	if err != nil {
		return nil, err
	}
	// A file name can contain a newline, so grep -Z separates the names with NUL.
	return strings.FieldsFunc(listing, func(r rune) bool { return r == '\x00' }), nil
}

func rewriteFiles(
	ctx context.Context,
	sh *shell.Shell,
	relocation relocation,
	files []string,
) error {
	return parallel.Each(ctx, lo.Chunk(files, filesPerSed),
		func(ctx context.Context, batch []string) error {
			args := slices.Concat([]string{"-Ei", "-e", relocation.sedScript(), "--"}, batch)
			return sh.Command("sed", args...).Env(cLocaleEnv).Quiet().Run(ctx)
		})
}
