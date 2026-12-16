package secrets

import (
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"testing"

	"github.com/hanselrd/dotfiles/internal/shell/shelltest"
)

func TestLoadRules(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name    string
		json    string
		want    map[string]rule
		wantErr error
	}{
		{
			"keys and armor of each secret",
			`{"a.age":{"publicKeys":["age1pq1k1","age1pq1k2"],"armor":true},"dir/b.age":{"publicKeys":["age1pq1k3"],"armor":false}}`,
			map[string]rule{
				"a":     {publicKeys: []string{"age1pq1k1", "age1pq1k2"}, isArmored: true},
				"dir/b": {publicKeys: []string{"age1pq1k3"}},
			},
			nil,
		},
		{
			"a name that leaves the directory",
			`{"../x.age":{"publicKeys":[],"armor":true}}`,
			nil,
			errNotLocal,
		},
		{
			"a name that climbs out later",
			`{"a/../../x.age":{"publicKeys":[],"armor":true}}`,
			nil,
			errNotLocal,
		},
		{"an absolute name", `{"/etc/x.age":{"publicKeys":[],"armor":true}}`, nil, errNotLocal},
		{
			"a classic recipient",
			`{"a.age":{"publicKeys":["age1pq1k1","age1classic"],"armor":true}}`,
			nil,
			errNotPostQuantum,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			sh, fake := shelltest.New(t)
			fake.Answer("nix", shelltest.Succeed(tt.json))

			got, err := loadRules(t.Context(), sh, t.TempDir())

			if !errors.Is(err, tt.wantErr) || !reflect.DeepEqual(got, tt.want) {
				t.Errorf("got %+v, %v; want %+v, %v", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestResolveNames(t *testing.T) {
	t.Parallel()
	dir := t.TempDir()
	w := workspace{
		secretsDir: dir,
		workingDir: filepath.Join(dir, "sub"),
		rules:      newRules([]string{"gh-token", "sub/deep"}),
	}
	tests := []struct {
		name    string
		args    []string
		want    []string
		wantErr error
	}{
		{"nothing means everything", nil, []string{"gh-token", "sub/deep"}, nil},
		{"relative to secrets", []string{"gh-token"}, []string{"gh-token"}, nil},
		{"with the .age suffix", []string{"gh-token.age"}, []string{"gh-token"}, nil},
		{"absolute path", []string{filepath.Join(dir, "gh-token")}, []string{"gh-token"}, nil},
		{"relative to the working directory", []string{"deep"}, []string{"sub/deep"}, nil},
		{"unknown", []string{"nope"}, nil, errNotManaged},
		{
			"two names for one secret",
			[]string{"gh-token", "gh-token.age"},
			[]string{"gh-token"},
			nil,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			got, err := w.resolveNames(tt.args)
			if !errors.Is(err, tt.wantErr) || !slices.Equal(got, tt.want) {
				t.Errorf("got %q, %v; want %q, %v", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestResolveNames_LinkedDir(t *testing.T) {
	t.Parallel()
	root := t.TempDir()
	secretsDir := filepath.Join(root, "real", "secrets")
	if err := os.MkdirAll(secretsDir, privateDirMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(filepath.Join(root, "real"), filepath.Join(root, "link")); err != nil {
		t.Fatal(err)
	}
	w := workspace{
		secretsDir: secretsDir,
		// As os.Getwd reports it.
		workingDir: filepath.Join(root, "link", "secrets"),
		rules:      newRules([]string{"gone"}),
	}

	// "gone" is a managed secret whose plaintext does not exist.
	got, err := w.resolveNames([]string{"./gone"})
	if err != nil || !slices.Equal(got, []string{"gone"}) {
		t.Errorf("got %q, %v", got, err)
	}
}

func FuzzResolveName(f *testing.F) {
	f.Add("token")
	f.Add("sub/token.age")
	f.Add("../token")
	f.Add("/etc/passwd")
	f.Add("./sub/../token")
	f.Add("")
	secretsDir := f.TempDir()
	workspace := workspace{
		secretsDir: secretsDir,
		workingDir: secretsDir,
		rules:      newRules([]string{"token", "sub/token"}),
	}
	f.Fuzz(func(t *testing.T, arg string) {
		name, err := workspace.resolveName(arg)
		if err != nil {
			return
		}
		if _, isManaged := workspace.rules[name]; !isManaged {
			t.Fatalf("resolveName(%q) = %q, which is not a managed secret", arg, name)
		}
	})
}
