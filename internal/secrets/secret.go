package secrets

import (
	"bytes"
	"context"
	"fmt"
	"log/slog"
	"os"
	"slices"
	"strings"

	"github.com/hanselrd/dotfiles/internal/shell"
)

const (
	ageNoMatchingKeyError = "no identity matched any of the recipients"
	ageBugReportLine      = "report unexpected or unhelpful errors"
	ageErrorPrefix        = "age: error: "
	ageUnknownFailure     = "age failed"
)

type state int

const (
	stateUnknown state = iota
	// No .age file, and the plaintext is missing or empty.
	stateAbsent
	statePlaintextOnly
	stateNoKey
	// The plaintext is missing or empty.
	stateEncryptedOnly
	stateInSync
	stateChanged
)

var stateNames = [...]string{
	stateUnknown:       "unknown",
	stateAbsent:        "absent",
	statePlaintextOnly: "plaintext only",
	stateNoKey:         "locked",
	stateEncryptedOnly: "encrypted only",
	stateInSync:        "in sync",
	stateChanged:       "changed",
}

var _ fmt.Stringer = state(0)

func (s state) String() string {
	if s < 0 || int(s) >= len(stateNames) {
		return fmt.Sprintf("state(%d)", int(s))
	}
	return stateNames[s]
}

// security: a secret never prints its bytes.
type secret struct {
	name  string
	state state
	// True also in the states that leave plaintext nil.
	hasPlaintext bool
	plaintext    []byte
	decrypted    []byte
}

var (
	_ slog.LogValuer = secret{}
	_ fmt.Formatter  = secret{}
)

func (s secret) LogValue() slog.Value {
	return slog.GroupValue(slog.String("name", s.name), slog.String("state", s.state.String()))
}

func (s secret) Format(f fmt.State, _ rune) {
	_, _ = fmt.Fprintf(f, "secret{%s, %s}", s.name, s.state)
}

func loadSecret(
	ctx context.Context,
	sh *shell.Shell,
	workspace workspace,
	name string,
) (secret, error) {
	plaintext, err := readPlaintext(workspace.root, name)
	if err != nil {
		return secret{}, err
	}

	_, hasEncrypted, err := findRegularFile(workspace.root, encryptedName(name))
	if err != nil {
		return secret{}, err
	}
	loaded := secret{name: name, hasPlaintext: len(plaintext) > 0}
	if !hasEncrypted {
		if loaded.hasPlaintext {
			loaded.state, loaded.plaintext = statePlaintextOnly, plaintext
		} else {
			loaded.state = stateAbsent
		}
		return loaded, nil
	}

	decrypted, isOpenable, err := readDecrypted(ctx, sh, workspace, name)
	switch {
	case err != nil:
		return secret{}, err
	case !isOpenable:
		loaded.state = stateNoKey
	case !loaded.hasPlaintext:
		loaded.state, loaded.decrypted = stateEncryptedOnly, decrypted
	case bytes.Equal(plaintext, decrypted):
		loaded.state = stateInSync
	default:
		loaded.state, loaded.plaintext, loaded.decrypted = stateChanged, plaintext, decrypted
	}
	return loaded, nil
}

func readPlaintext(root *os.Root, name string) ([]byte, error) {
	size, found, err := findRegularFile(root, name)
	if err != nil || !found || size == 0 {
		return nil, err
	}
	return root.ReadFile(name)
}

// readDecrypted returns isOpenable false and no error for a file that no key can open. Any
// other failure, such as a corrupt file, is an error.
func readDecrypted(
	ctx context.Context,
	sh *shell.Shell,
	workspace workspace,
	name string,
) (decrypted []byte, isOpenable bool, err error) {
	args := slices.Concat(
		[]string{"-d"},
		workspace.privateKeyArgs(),
		[]string{"--", encryptedName(name)},
	)
	result, err := sh.Command("age", args...).
		Dir(workspace.secretsDir).
		Sensitive().
		AllowAnyExitCode().
		ReadResult(ctx)
	switch {
	case err != nil:
		return nil, false, err
	// An interrupt, and not a secret without a key.
	case ctx.Err() != nil:
		return nil, false, ctx.Err()
	case result.ExitCode == shell.ExitSuccess:
		return []byte(result.Stdout), true, nil
	case strings.Contains(result.Stderr, ageNoMatchingKeyError):
		return nil, false, nil
	}
	return nil, false, fmt.Errorf("decrypting %s: %s", name, findCause(result.Stderr))
}

func findCause(stderr string) string {
	lines := strings.FieldsFunc(stderr, func(r rune) bool { return r == '\n' })
	lines = slices.DeleteFunc(lines, func(line string) bool {
		return strings.Contains(line, ageBugReportLine)
	})
	if len(lines) == 0 {
		return ageUnknownFailure
	}
	return strings.TrimPrefix(lines[len(lines)-1], ageErrorPrefix)
}
