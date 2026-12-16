package shell

import (
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strconv"
	"strings"

	"github.com/samber/lo"
	"mvdan.cc/sh/v3/syntax"

	"github.com/hanselrd/dotfiles/internal/shell/internal/marker"
)

const maxPrintfInputBytes = 80

// A word with a non-printable character gets the bash form.
func quoteWord(word string) (quoted string, needsBash bool) {
	if quoted, err := syntax.Quote(word, syntax.LangPOSIX); err == nil {
		return quoted, false
	}
	if quoted, err := syntax.Quote(word, syntax.LangBash); err == nil {
		return quoted, true
	}
	// Only a NUL byte causes this.
	return strconv.Quote(word), true
}

var optionValuePrefix = regexp.MustCompile(`^--?[A-Za-z0-9][-A-Za-z0-9_]*=`)

// quoteArg quotes only the value of an option such as --short=6, because the equals sign of
// the option needs no quote.
func quoteArg(arg string) (quoted string, needsBash bool) {
	if flag := optionValuePrefix.FindString(arg); flag != "" {
		quotedValue, isBash := quoteWord(arg[len(flag):])
		return flag + quotedValue, isBash
	}
	return quoteWord(arg)
}

func quoteWords(words ...string) (line string, needsBash bool) {
	quoted := lo.Map(words, func(word string, _ int) string {
		quotedWord, isBash := quoteArg(word)
		needsBash = needsBash || isBash
		return quotedWord
	})
	return strings.Join(quoted, " "), needsBash
}

func quoteAssignments(entries []string) (line string, needsBash bool) {
	quoted := lo.Map(entries, func(entry string, _ int) string {
		name, value, found := strings.Cut(entry, "=")
		if !found {
			quotedEntry, isBash := quoteWord(entry)
			needsBash = needsBash || isBash
			return quotedEntry
		}
		quotedValue, isBash := quoteWord(value)
		needsBash = needsBash || isBash
		return name + "=" + quotedValue
	})
	return strings.Join(quoted, " "), needsBash
}

func displayDir(dir string) string {
	workingDir, err := os.Getwd()
	if err != nil || !filepath.IsAbs(dir) {
		return dir
	}
	relative, err := filepath.Rel(workingDir, dir)
	switch {
	case err != nil, relative == "..", strings.HasPrefix(relative, ".."+string(filepath.Separator)):
		return dir
	case relative == ".":
		return ""
	}
	return relative
}

func (c *Command) render() (line string, needsBash bool) {
	line, needsBash = quoteWords(c.argv...)
	if len(c.env) > 0 {
		assignments, isBash := quoteAssignments(c.env)
		line, needsBash = assignments+" "+line, needsBash || isBash
	}
	line, isBash := c.withInput(line)
	needsBash = needsBash || isBash
	if dir := displayDir(c.dir); c.dir != "" && dir != "" {
		quotedDir, isBash := quoteWord(dir)
		line, needsBash = "(cd "+quotedDir+" && "+line+")", needsBash || isBash
	}
	return line, needsBash
}

func (c *Command) withInput(line string) (result string, needsBash bool) {
	switch {
	case c.loggedInputPath != "":
		file, isBash := quoteWord(c.loggedInputPath)
		return line + " < " + file, isBash
	case c.input == nil:
		return line, false
	case c.isSensitive:
		return line + " < (hidden)", false
	case *c.input == "":
		return line + " < /dev/null", false
	}
	body, hasNewline := strings.CutSuffix(*c.input, "\n")
	if strings.Contains(body, "\n") || len(body) > maxPrintfInputBytes {
		return line + fmt.Sprintf(
			" < (%d lines, -vv shows them)",
			strings.Count(body, "\n")+1,
		), false
	}
	format := "'%s'"
	if hasNewline {
		format = `'%s\n'`
	}
	quotedBody, isBash := quoteWord(body)
	return "printf " + format + " " + quotedBody + " | " + line, isBash
}

func (c *Command) announcement() (mark, line string) {
	line, needsBash := c.render()
	return shellMarker(needsBash), line
}

func shellMarker(needsBash bool) string {
	if needsBash {
		return marker.BashCommand
	}
	return marker.Command
}

func (c *Command) String() string {
	line, _ := c.render()
	return line
}
