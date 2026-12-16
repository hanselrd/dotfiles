package secrets

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"

	"github.com/samber/lo"
)

const (
	keysDirName      = "keys"
	privateKeySuffix = ".key"
	publicKeySuffix  = ".pub"

	postQuantumIdentityPrefix  = "AGE-SECRET-KEY-PQ-1"
	postQuantumRecipientPrefix = "age1pq1"
	ageCommentPrefix           = "#"
)

var (
	errKeyPairExists  = errors.New("key pair already exists")
	errNotPostQuantum = errors.New("not a post-quantum age key")
)

func isPostQuantumIdentity(output string) bool {
	identities := lo.Reject(strings.Split(output, "\n"), func(line string, _ int) bool {
		return line == "" || strings.HasPrefix(line, ageCommentPrefix)
	})
	return len(identities) > 0 && hasPrefixOnEveryLine(identities, postQuantumIdentityPrefix)
}

func isPostQuantumRecipient(output string) bool {
	recipients := lo.Compact(strings.Split(output, "\n"))
	return len(recipients) > 0 && hasPrefixOnEveryLine(recipients, postQuantumRecipientPrefix)
}

func hasPrefixOnEveryLine(lines []string, prefix string) bool {
	return lo.EveryBy(lines, func(line string) bool { return strings.HasPrefix(line, prefix) })
}

func privateKeyName(color string) string {
	return filepath.Join(keysDirName, color+privateKeySuffix)
}

func publicKeyName(color string) string {
	return filepath.Join(keysDirName, color+publicKeySuffix)
}

func writePrivateKey(root *os.Root, name string, data []byte) error {
	// security: git keeps an empty placeholder, so O_EXCL cannot guard this file. The open call
	// does not truncate, and the size check comes before the first write.
	file, err := root.OpenFile(name, os.O_WRONLY|os.O_CREATE, privateFileMode)
	if err != nil {
		return err
	}
	info, err := file.Stat()
	if err != nil {
		return closeAfter(file, err)
	}
	if info.Size() > 0 {
		return closeAfter(file, errKeyPairExists)
	}
	return closeAfter(file, writeWithMode(file, data, privateFileMode))
}

func writePublicKey(root *os.Root, name string, data []byte) error {
	file, err := root.OpenFile(name, os.O_WRONLY|os.O_CREATE|os.O_EXCL, publicFileMode)
	if errors.Is(err, fs.ErrExist) {
		return errKeyPairExists
	}
	if err != nil {
		return err
	}
	return closeAfter(file, writeWithMode(file, data, publicFileMode))
}

// truncatePrivateKey keeps the file because git tracks the empty placeholder.
func truncatePrivateKey(root *os.Root, name string) error {
	file, err := root.OpenFile(name, os.O_WRONLY|os.O_TRUNC, 0)
	if err != nil {
		return err
	}
	return file.Close()
}

func listNonEmptyPrivateKeys(root *os.Root) ([]string, error) {
	files, err := fs.Glob(root.FS(), keysDirName+"/*"+privateKeySuffix)
	if err != nil {
		return nil, fmt.Errorf("finding the private keys: %w", err)
	}
	return lo.Filter(
		files,
		func(file string, _ int) bool { return isNonEmptyFile(root, file) },
	), nil
}
