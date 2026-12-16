package secrets

import "testing"

func TestOperation_Decide(t *testing.T) {
	t.Parallel()
	noKey := decision{label: labelSkipped, note: "cannot decrypt"}
	changed := decision{label: labelChanged, isChange: true}
	changedConfirmed := decision{label: labelChanged, isChange: true, needsConfirmation: true}
	newConfirmed := decision{label: labelNew, isChange: true, needsConfirmation: true}
	overwrite := decision{
		label:             labelOverwrite,
		isChange:          true,
		note:              "local edits are lost",
		needsConfirmation: true,
	}
	newFile := decision{label: labelNew, isChange: true}
	notDecrypted := decision{label: labelSkipped, note: "not decrypted"}
	noAge := decision{label: labelSkipped, note: "no .age yet"}
	restore := decision{label: labelRestore, isChange: true}
	operations := []struct {
		operation operation
		name      string
		want      map[state]decision
	}{
		{
			diffOperation,
			"diff",
			map[state]decision{
				stateNoKey:         noKey,
				stateChanged:       changed,
				statePlaintextOnly: newFile,
				stateEncryptedOnly: notDecrypted,
			},
		},
		{
			encryptOperation,
			"encrypt",
			map[state]decision{
				stateNoKey:         noKey,
				stateChanged:       changedConfirmed,
				statePlaintextOnly: newConfirmed,
				stateEncryptedOnly: notDecrypted,
			},
		},
		{
			decryptOperation,
			"decrypt",
			map[state]decision{
				stateNoKey:         noKey,
				stateChanged:       overwrite,
				statePlaintextOnly: noAge,
				stateEncryptedOnly: restore,
			},
		},
	}
	states := []state{
		stateUnknown,
		stateAbsent,
		statePlaintextOnly,
		stateNoKey,
		stateEncryptedOnly,
		stateInSync,
		stateChanged,
	}
	for _, op := range operations {
		for _, state := range states {
			t.Run(op.name+"/"+state.String(), func(t *testing.T) {
				t.Parallel()
				want := op.want[state]
				got := op.operation.decide(state)
				if got != want {
					t.Errorf("decide(%s) = %+v, want %+v", state, got, want)
				}
				if got.isSilent() != (want == decision{}) {
					t.Errorf("isSilent = %t for %+v", got.isSilent(), got)
				}
			})
		}
	}
}

func TestOperation_Values(t *testing.T) {
	t.Parallel()
	if !diffOperation.isReadOnly() || encryptOperation.isReadOnly() ||
		decryptOperation.isReadOnly() {
		t.Error("only encrypt and decrypt write files")
	}
	if diffOperation.isDecryptedNewSide || encryptOperation.isDecryptedNewSide ||
		!decryptOperation.isDecryptedNewSide {
		t.Error("only decrypt shows the .age content as the new side")
	}
}
