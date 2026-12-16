package secrets

import (
	"context"

	"github.com/hanselrd/dotfiles/internal/shell"
)

type writeFunc func(ctx context.Context, sh *shell.Shell, workspace workspace, secret secret) error

type operation struct {
	name        string
	gerund      string
	result      label
	writeSecret writeFunc

	onChanged       decision
	onPlaintextOnly decision
	onEncryptedOnly decision

	isDecryptedNewSide bool
}

var (
	diffOperation = operation{
		name:            "diff",
		onChanged:       decision{label: labelChanged, isChange: true},
		onPlaintextOnly: decision{label: labelNew, isChange: true},
		onEncryptedOnly: decision{label: labelSkipped, note: "not decrypted"},
	}
	encryptOperation = operation{
		name:            "encrypt",
		gerund:          "encrypting",
		result:          labelEncrypted,
		writeSecret:     writeEncrypted,
		onChanged:       decision{label: labelChanged, isChange: true, needsConfirmation: true},
		onPlaintextOnly: decision{label: labelNew, isChange: true, needsConfirmation: true},
		onEncryptedOnly: decision{label: labelSkipped, note: "not decrypted"},
	}
	decryptOperation = operation{
		name:        "decrypt",
		gerund:      "decrypting",
		result:      labelDecrypted,
		writeSecret: writePlaintext,
		onChanged: decision{
			label:             labelOverwrite,
			isChange:          true,
			note:              "local edits are lost",
			needsConfirmation: true,
		},
		onPlaintextOnly:    decision{label: labelSkipped, note: "no .age yet"},
		onEncryptedOnly:    decision{label: labelRestore, isChange: true},
		isDecryptedNewSide: true,
	}
)

type decision struct {
	label             label
	isChange          bool
	note              string
	needsConfirmation bool
}

func (o operation) isReadOnly() bool { return o.writeSecret == nil }

func (d decision) isSilent() bool { return d.label == labelNone }

func (o operation) decide(state state) decision {
	switch state {
	case stateNoKey:
		return decision{label: labelSkipped, note: "cannot decrypt"}
	case stateChanged:
		return o.onChanged
	case statePlaintextOnly:
		return o.onPlaintextOnly
	case stateEncryptedOnly:
		return o.onEncryptedOnly
	case stateUnknown, stateAbsent, stateInSync:
	}
	return decision{}
}
