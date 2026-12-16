package shell

import (
	"slices"
	"strings"
	"testing"
)

func FuzzLineWriter(f *testing.F) {
	f.Add("one\ntwo\n", 3)
	f.Add("no newline at the end", 5)
	f.Add("\n\n", 1)
	f.Add("", 0)
	f.Fuzz(func(t *testing.T, input string, split int) {
		var lines []string
		w := &lineWriter{emit: func(line string) { lines = append(lines, line) }}
		split = max(0, min(split, len(input)))
		for _, chunk := range []string{input[:split], input[split:]} {
			if n, err := w.Write([]byte(chunk)); err != nil || n != len(chunk) {
				t.Fatalf("Write(%q) = %d, %v", chunk, n, err)
			}
		}
		w.flush()

		if len(input) > maxLoggedLineBytes {
			t.Skip("a long line is cut on purpose")
		}
		if got, want := strings.Join(lines, "\n"), strings.TrimSuffix(input, "\n"); got != want {
			t.Fatalf("lines %q rejoin to %q, want %q", lines, got, want)
		}
	})
}

func TestLineWriter_Write(t *testing.T) {
	t.Parallel()
	long := strings.Repeat("x", maxLoggedLineBytes*3)
	tests := []struct {
		name   string
		chunks []string
		want   []string
	}{
		{"lines in one write", []string{"a\nb\n"}, []string{"a", "b"}},
		{"a line in many writes", []string{"a", "b", "c\nd"}, []string{"abc", "d"}},
		{"empty lines", []string{"\n\n"}, []string{"", ""}},
		{
			"a long line is cut, whichever way the writes split it",
			[]string{long[:7], long[7:], "\nnext\n"},
			[]string{long[:maxLoggedLineBytes] + "…", "next"},
		},
		{
			"a line of the longest size is whole",
			[]string{long[:maxLoggedLineBytes] + "\n"},
			[]string{long[:maxLoggedLineBytes]},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			var got []string
			w := &lineWriter{emit: func(line string) { got = append(got, line) }}

			for _, chunk := range tt.chunks {
				if n, err := w.Write([]byte(chunk)); err != nil || n != len(chunk) {
					t.Fatalf("Write returned %d, %v for %d bytes", n, err, len(chunk))
				}
			}
			w.flush()

			if !slices.Equal(got, tt.want) {
				t.Errorf("lines = %q, want %q", got, tt.want)
			}
		})
	}
}
