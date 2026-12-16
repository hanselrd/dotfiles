package secrets

import (
	"slices"
	"testing"
)

func TestPlan_RowsAndChanges(t *testing.T) {
	t.Parallel()
	p := plan{operation: decryptOperation, secrets: []secret{
		{name: "same", state: stateInSync},
		{name: "empty", state: stateEncryptedOnly},
		{name: "fresh", state: statePlaintextOnly},
	}}

	wantRows := []planRow{
		{labelRestore, "empty", ""},
		{labelSkipped, "fresh", "no .age yet"},
	}
	if got := p.rows(); !slices.Equal(got, wantRows) {
		t.Errorf("rows = %+v, want %+v", got, wantRows)
	}
	if got := p.changes(); len(got) != 1 || got[0].name != "empty" {
		t.Errorf("pending = %+v, want just empty", got)
	}
}
