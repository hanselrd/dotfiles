// Package build holds the values that the build writes into every binary with -ldflags -X
// (see modules/packages/default.nix). A plain `go build` keeps the defaults.
package build

var Version = "dev"
