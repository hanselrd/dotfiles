package nix

import (
	"net/url"
	"regexp"
	"strings"

	"github.com/samber/lo"
)

// The program does not trust the build log. With --keep-going, the log holds the output of
// every build. Text after "specified:" or "got:" counts only when it is a hash. Other text
// would reach the Nix sources.
const sriHashPattern = `sha(?:256|512)-[A-Za-z0-9+/]+=*`

// The patterns below start with these markers. ParseHashMismatches skips every line without
// a marker, because the log is large and the patterns cost more than a substring search.
const (
	specifiedMarker       = "specified:"
	gotMarker             = "got:"
	narHashMismatchMarker = "NAR hash mismatch"
)

var (
	specifiedPattern = regexp.MustCompile(specifiedMarker + `\s*(` + sriHashPattern + `)`)
	gotPattern       = regexp.MustCompile(gotMarker + `\s*(` + sriHashPattern + `)`)

	// builtins.fetchTree reports the two quoted hashes in an order that the words do not
	// suggest. The order can change between Nix versions.
	narHashMismatchPattern = regexp.MustCompile(
		narHashMismatchMarker + ` in input '[^']*[?&]narHash=(?P<urlHash>[^&']+)[^']*', ` +
			`expected '(?P<firstHash>` + sriHashPattern + `)' but got '(?P<secondHash>` + sriHashPattern + `)'`,
	)
	urlHashGroup    = narHashMismatchPattern.SubexpIndex("urlHash")
	firstHashGroup  = narHashMismatchPattern.SubexpIndex("firstHash")
	secondHashGroup = narHashMismatchPattern.SubexpIndex("secondHash")

	hashGroup = 1

	fullSRIHashPattern = regexp.MustCompile(`^` + sriHashPattern + `$`)
)

type HashMismatch struct{ Specified, Actual string }

func fetchTreeMismatch(escapedSpecified, quotedA, quotedB string) (HashMismatch, bool) {
	// PathUnescape does not turn "+" into a space, and a hash can contain "+".
	specified, err := url.PathUnescape(escapedSpecified)
	if err != nil || !fullSRIHashPattern.MatchString(specified) {
		return HashMismatch{}, false
	}
	switch {
	case quotedA == specified && quotedB != specified:
		return HashMismatch{Specified: specified, Actual: quotedB}, true
	case quotedB == specified && quotedA != specified:
		return HashMismatch{Specified: specified, Actual: quotedA}, true
	default:
		return HashMismatch{}, false
	}
}

// ParseHashMismatches returns each distinct pair once, because --keep-going can report the
// same pair more than once.
func ParseHashMismatches(buildLog string) []HashMismatch {
	mismatches := []HashMismatch{}
	var specified string
	for line := range strings.Lines(buildLog) {
		if !strings.Contains(line, specifiedMarker) && !strings.Contains(line, gotMarker) &&
			!strings.Contains(line, narHashMismatchMarker) {
			continue
		}
		if match := narHashMismatchPattern.FindStringSubmatch(line); match != nil {
			mismatch, ok := fetchTreeMismatch(
				match[urlHashGroup],
				match[firstHashGroup],
				match[secondHashGroup],
			)
			if ok {
				mismatches = append(mismatches, mismatch)
			}
			continue
		}
		if match := specifiedPattern.FindStringSubmatch(line); match != nil {
			specified = match[hashGroup]
		} else if match := gotPattern.FindStringSubmatch(line); match != nil && specified != "" {
			mismatches = append(
				mismatches,
				HashMismatch{Specified: specified, Actual: match[hashGroup]},
			)
			specified = ""
		}
	}
	return lo.Uniq(mismatches)
}
