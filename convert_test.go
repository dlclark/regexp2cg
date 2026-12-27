package main

import (
	"bytes"
	"context"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/dlclark/regexp2/v2/syntax"
	"github.com/pkg/errors"
)

func problem(t *testing.T, input string, args ...interface{}) {
	t.Helper()
	t.Errorf(input, args...)
}

func validateNoMatch(t *testing.T, pattern string, m string, toMatch string) {
	t.Helper()
	if len(m) == 0 || m == "No match\n" {
		return
	}

	problem(t, "Expected no match\npattern: %q\ninput:   %q\noutput:  %q", pattern, toMatch, m)
}

func validateMatch(t *testing.T, pattern string, m string, line, toMatch string) {
	t.Helper()
	if len(m) == 0 {
		// already error'd earlier up stream
		return
	}

	if m == "No match\n" {
		// we didn't match, but should have
		problem(t, "Expected match\npattern: %q\ninput:   %q\nwant:    %q\noutput:  %q", pattern, toMatch, line, m)
		return
	}

	// find our line in our output
	lines := strings.Split(m, "\n")
	if !slices.Contains(lines, line) {
		// we did not find our line in the input
		problem(t, "Missing expected match line\npattern: %q\ninput:   %q\nwant:    %q\noutput:  %q\nlines:   %#v", pattern, toMatch, line, m, lines)
	}
}

func TestLargeEmptyRepeatIsReduced(t *testing.T) {
	pattern := `a(?:){50000000}b`
	exec := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, exec, "ab", " 0: ab")
	runNoMatch(t, pattern, exec, "ac")
}

func TestIgnoreCaseAlternationMatchesWholeBranch(t *testing.T) {
	pattern := `(?i:'s|'t|'re)`
	exec := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, exec, "'RE", " 0: 'RE")
}

func TestGeneratedInlineOptionsInConditionalBranches(t *testing.T) {
	pattern := `(?(cat)(?i:CAT)|(?i)dog)s`
	exec := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, exec, "cats", " 0: cats")
	runMatch(t, pattern, exec, "DOGs", " 0: DOGs")
	runNoMatch(t, pattern, exec, "DOGS")
}

func TestGeneratedNestedConditional(t *testing.T) {
	pattern := `(?(?=c)(?(?=(?<prefix>ca))(?i:CAT)|cog)|dog)`
	exec := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, exec, "caT", " 1: ca")
	runMatch(t, pattern, exec, "cog", " 0: cog")
	runMatch(t, pattern, exec, "dog", " 0: dog")
}

func TestGeneratedAlternationWithNegatedPrefix(t *testing.T) {
	// regexp2 issue #119: the starting-character search must retain the
	// literal branch when another branch starts with a negated character.
	for _, tc := range []struct {
		pattern, input, match string
		noMatch               string
	}{
		{`a.|.b`, "ac", "ac", "a\n"},
		{`a.|.b`, "cb", "cb", "\nb"},
		{`a.|.b`, "界aé", `a\xc3\xa9`, ""},
		{`.b|a.`, "ac", "ac", ""},
		{`a[^x]|[^x]b`, "ab", "ab", "xb"},
		{`x[^x]|[^x]b`, "xb", "xb", "xx"},
		{`\d.|.b`, "1c", "1c", ""},
		{`a[^\x00]|[^\x00]b`, "ab", "ab", `\x00b`},
		{`a[^\x{10fffe}]|[^\x{10fffe}]b`, "a\U0010ffff", `a\xf4\x8f\xbf\xbf`, ""},
		{`a[^\x{10ffff}]|[^\x{10ffff}]b`, "ab", "ab", "\U0010ffffb"},
		{`a.|.+b`, "ac", "ac", ""},
		{`a.|.+?b`, "ac", "ac", ""},
		{`a.|(?>.+)b`, "ac", "ac", ""},
	} {
		t.Run(tc.pattern+"/"+tc.input, func(t *testing.T) {
			exec := generateAndCompile(t, tc.pattern, 0)
			runMatch(t, tc.pattern, exec, tc.input, " 0: "+tc.match)
			if tc.noMatch != "" {
				runNoMatch(t, tc.pattern, exec, tc.noMatch)
			}
		})
	}
}

func TestGeneratedSyntaxExtensions(t *testing.T) {
	tests := []struct {
		name    string
		pattern string
		options syntax.RegexOptions
		input   string
		match   string
	}{
		{name: "literal quoting", pattern: `\A\Qfoo.bar[0]+\E\z`, input: `foo.bar[0]+`, match: ` 0: foo.bar[0]+`},
		{name: "unicode newline", pattern: `\A\R{2}\z`, input: "\r\n\n", match: ` 0: \x0d\x0a\x0a`},
		{name: "unicode newline right to left", pattern: `\R`, options: syntax.RightToLeft, input: "x\r\ny", match: ` 0: \x0d\x0a`},
		{name: "grapheme clusters", pattern: `\A\X{3}\z`, input: "a\u0301b\r\n", match: ` 0: a\xcc\x81b\x0d\x0a`},
		{name: "grapheme right to left", pattern: `\X`, options: syntax.RightToLeft, input: "a\u0301b", match: " 0: b"},
		{name: "unicode property aliases", pattern: `\A\p{InCB=Linker}\z`, input: "\u094D", match: ` 0: \xe0\xa5\x8d`},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			exec := generateAndCompile(t, tt.pattern, tt.options)
			runMatch(t, tt.pattern, exec, tt.input, tt.match)
		})
	}
}

func TestGraphemeIsAtomic(t *testing.T) {
	pattern := `\A\X\p{GCB=Extend}\z`
	exec := generateAndCompile(t, pattern, 0)
	runNoMatch(t, pattern, exec, "a\u0301")
}

func TestPossessiveQuantifierDoesNotBacktrack(t *testing.T) {
	pattern := `\Aa++a\z`
	exec := generateAndCompile(t, pattern, 0)
	runNoMatch(t, pattern, exec, "aa")
}

func TestGeneratedLeftContextWordBoundary(t *testing.T) {
	pattern := `\bfoo`
	exec := generateAndCompile(t, pattern, 0)
	runNoMatch(t, pattern, exec, "xxxfoo")
	runMatch(t, pattern, exec, "xxx foo", " 0: foo")
}

func TestGeneratedLeftContextLookbehind(t *testing.T) {
	pattern := `(?<=x)foo`
	exec := generateAndCompile(t, pattern, 0)
	runNoMatch(t, pattern, exec, strings.Repeat("z", 40)+"yfoo")
	runMatch(t, pattern, exec, strings.Repeat("z", 40)+"xfoo", " 0: foo")
}

func TestGeneratedLeadingStringsFindMode(t *testing.T) {
	var buf bytes.Buffer
	c, err := newConverter(&buf, "main")
	if err != nil {
		t.Fatal(err)
	}
	if err := c.addRegexp("MyFile.go:1:1", "MyPattern", `(?:apple|tiger)\d+`, 0, false, nil); err != nil {
		t.Fatal(err)
	}
	if err := c.addFooter(); err != nil {
		t.Fatal(err)
	}
	got := buf.String()
	if !strings.Contains(got, "multiple strings that could begin the match") {
		t.Fatalf("expected leading-strings find mode, generated:\n%s", got)
	}

	exec := generateAndCompile(t, `(?:apple|tiger)\d+`, 0)
	runMatch(t, `(?:apple|tiger)\d+`, exec, strings.Repeat("z", 200)+"tiger9", " 0: tiger9")
}

func TestGeneratedNegatedClassIsNotLeadingStrings(t *testing.T) {
	var buf bytes.Buffer
	c, err := newConverter(&buf, "main")
	if err != nil {
		t.Fatal(err)
	}
	if err := c.addRegexp("MyFile.go:1:1", "MyPattern", `a[^bc]d`, 0, false, nil); err != nil {
		t.Fatal(err)
	}
	if err := c.addFooter(); err != nil {
		t.Fatal(err)
	}
	got := buf.String()
	if strings.Contains(got, "multiple strings that could begin the match") {
		t.Fatalf("negated class was treated as leading strings:\n%s", got)
	}

	exec := generateAndCompile(t, `a[^bc]d`, 0)
	runMatch(t, `a[^bc]d`, exec, "aed", " 0: aed")
	runNoMatch(t, `a[^bc]d`, exec, "abd")
}

func TestGeneratedUnionOfNegatedUnicodeCategories(t *testing.T) {
	pattern := `[\P{L}\P{Lu}]`
	binary := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, binary, "a", " 0: a")
	runNoMatch(t, pattern, binary, "A")
}

func TestGeneratedLeftContextMetadata(t *testing.T) {
	tests := []struct {
		pattern string
		want    int
	}{
		{pattern: `foo`, want: 0},
		{pattern: `\bfoo`, want: 1},
		{pattern: `(?m)^foo`, want: 1},
		{pattern: `\Afoo`, want: 1},
		{pattern: `(?<=x)foo`, want: -1},
		{pattern: `\Gfoo`, want: -1},
	}
	for _, tt := range tests {
		t.Run(tt.pattern, func(t *testing.T) {
			var buf bytes.Buffer
			c, err := newConverter(&buf, "main")
			if err != nil {
				t.Fatal(err)
			}
			if err := c.addRegexp("MyFile.go:1:1", "MyPattern", tt.pattern, 0, false, nil); err != nil {
				t.Fatal(err)
			}
			if err := c.addFooter(); err != nil {
				t.Fatal(err)
			}
			want := fmt.Sprintf("LeftContextRunes:%d", tt.want)
			got := strings.ReplaceAll(buf.String(), " ", "")
			if !strings.Contains(got, want) {
				t.Fatalf("generated engine missing LeftContextRunes: %d:\n%s", tt.want, buf.String())
			}
		})
	}
}

// returns the path to an executable for running tests against this pattern
func generateAndCompile(t *testing.T, pattern string, opts syntax.RegexOptions) string {
	t.Helper()
	genPattern, err := os.CreateTemp("", "*.go")
	if err != nil {
		panic("could not create tmp file: " + err.Error())
	}
	t.Logf("generated regex source\npattern: %q\noptions: %v\nsource:  %s", pattern, opts, genPattern.Name())
	c, err := newConverter(genPattern, "main")
	if err != nil {
		t.Error(errors.Wrap(err, "code generation error"))
	}
	if err := c.addRegexp("MyFile.go:120:10", "MyPattern", pattern, opts, false, []string{getOptString(opts)}); err != nil {
		t.Error(errors.Wrap(err, "code generation error"))
	}
	if err := c.addFooter(); err != nil {
		t.Error(errors.Wrap(err, "code generation error"))
	}

	// compile our tmp file

	// get our output file name
	outFile, _ := os.CreateTemp("", "")

	// get go path
	goPath, _ := exec.LookPath("go")

	// customize the main file for this pattern
	mainFile, _ := os.CreateTemp("", "*.go")
	origMainFile, _ := filepath.Abs("_runtestmain.go")
	mainContent, _ := os.ReadFile(origMainFile)
	mainContent = bytes.Replace(mainContent, []byte("__PATTERN__"), []byte(fmt.Sprintf("%#v", pattern)), 1)
	mainContent = bytes.Replace(mainContent, []byte("__OPTIONS__"), []byte(fmt.Sprintf("%#v", opts)), 1)
	mainFile.Write(mainContent) // nolint:errcheck

	// build!
	cmd := exec.Command(goPath, "build", "-o", outFile.Name(), genPattern.Name(), mainFile.Name())
	if out, err := cmd.CombinedOutput(); err != nil {
		t.Logf("generated regex build failed\npattern: %q\nsource:  %s\nmain:    %s\noutput:  %s", pattern, genPattern.Name(), mainFile.Name(), string(out))
		t.Errorf("build error for pattern %q", pattern)
		os.Remove(outFile.Name()) // nolint:errcheck
		return ""
	}

	// our executable!
	t.Logf("compiled regex test binary\npattern: %q\nsource:  %s\nmain:    %s\nbinary:  %s", pattern, genPattern.Name(), mainFile.Name(), outFile.Name())
	return outFile.Name()
}

func matchString(t *testing.T, pattern string, reExec string, toMatch string) string {
	t.Helper()
	if len(reExec) == 0 {
		t.Logf("skipping match because regex executable was not built\npattern: %q\ninput:   %q", pattern, toMatch)
		return ""
	}

	escp := ""
	var err error
	if toMatch != "\\" {
		escp = toMatch // unEscapeToMatch(toMatch)
	}
	//t.Logf("Testing: %v", escp)
	cmd := exec.Command(reExec, escp)
	out, err := cmd.CombinedOutput()
	if err != nil {
		problem(t, "Error running generated regex\npattern: %q\ninput:   %q\nbinary:  %s\nerror:   %v\noutput:  %q", pattern, toMatch, reExec, err, string(out))
	}
	//t.Logf("Result: %v", string(out))
	return string(out)
}

func TestGeneratedRequiredLandmarkOverlaps(t *testing.T) {
	for _, tc := range []struct {
		pattern, input, want string
	}{
		{`\S*([ac]{1,3})[a-c]\1`, "aaa", "aaa"},
		{`\S*([a ]{1,3}\s+|x)a()`, " a a", " a a"},
		{`\S*(abc|b)c()`, "abc", "abc"},
		{`\S*(ab|[ac])b()`, "ab", "ab"},
		{`\S*(\t|\s*b)c()`, " \tbc", ` \x09bc`},
		{`\S*(\t|\s*b)c()`, " \t \tbc", ` \x09 \x09bc`},
		{`\S*(\t|\s*b|\s*c)a()`, "aa ca", "aa ca"},
		{`\S*\B(\t|\s*b)c()`, "  bc", "  bc"},
		{`\S*\b(\t|\s*b)c()`, "a bc", "a bc"},
		{`\S*(?m:^)(a|\s*b)c()`, "xx\n bc", " bc"},
		{`\S*\G(a|\s*b)c()`, " bc", " bc"},
		{`\S*(ab|[cd]{2147483646})z()`, "__abz", "__abz"},
	} {
		t.Run(tc.pattern+"/"+tc.input, func(t *testing.T) {
			binary := generateAndCompile(t, tc.pattern, 0)
			runMatch(t, tc.pattern, binary, tc.input, " 0: "+tc.want)
		})
	}
}

func TestGeneratedGreedyLoopWithSmallFollowingSet(t *testing.T) {
	for _, pattern := range []string{`\S*([ac]{1,3})[a-c]\1`, `\S*([ace]{1,3})[a-c]\1`} {
		binary := generateAndCompile(t, pattern, 0)
		runMatch(t, pattern, binary, "ababa", " 0: ababa")
	}
}

func TestGeneratedPrefixAnalysisPreservesMatches(t *testing.T) {
	for _, tc := range []struct {
		pattern, input, want string
	}{
		{`(?:a[bc]){2}d`, "abacd", "abacd"},
		{`(abc)|(ade)|(abf)`, "ade", "ade"},
		{`(a😀x)|(a😁y)`, "a😁y", `a\xf0\x9f\x98\x81y`},
	} {
		t.Run(tc.pattern, func(t *testing.T) {
			binary := generateAndCompile(t, tc.pattern, 0)
			runMatch(t, tc.pattern, binary, tc.input, " 0: "+tc.want)
			runNoMatch(t, tc.pattern, binary, "xyz")
		})
	}
}

func TestGeneratedOverlappingLoopsPreserveBacktracking(t *testing.T) {
	pattern := `^[ab]*([bc]*)c\1$`
	binary := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, binary, "bcb", " 0: bcb")
	runMatch(t, pattern, binary, "bcb", " 1: b")
}

func TestGeneratedGreedyLoopBeforeNegatedRange(t *testing.T) {
	pattern := `\A.*[^a-d]x`
	binary := generateAndCompile(t, pattern, 0)
	runMatch(t, pattern, binary, "a!x", " 0: a!x")
	runMatch(t, pattern, binary, "a!xb?x", " 0: a!xb?x")
	runMatch(t, pattern, binary, "a!xbcx", " 0: a!x")
	runMatch(t, pattern, binary, "aéx", ` 0: a\xc3\xa9x`)
	runNoMatch(t, pattern, binary, "abcdx")
}

func TestGeneratedNestedQuantifierOrder(t *testing.T) {
	pattern := `(?:a{2,4})+`
	binary := generateAndCompile(t, pattern, syntax.RE2)
	runMatch(t, pattern, binary, "aaaaa", " 0: aaaa")

	pattern = `^(?:.{2,4}?){1,2}?a`
	binary = generateAndCompile(t, pattern, syntax.ECMAScript)
	runMatch(t, pattern, binary, "bbbaa", " 0: bbbaa")
}

func TestGeneratedNestedQuantifierBacktracking(t *testing.T) {
	pattern := `^(?:a{2,4})+(?:a|aa)$`
	binary := generateAndCompile(t, pattern, syntax.RE2)
	runMatch(t, pattern, binary, "aaaaa", " 0: aaaaa")

	// A failed suffix must not retry every partition of the same run.
	ctx, cancel := context.WithTimeout(t.Context(), 5*time.Second)
	defer cancel()
	input := strings.Repeat("a", 200) + "x"
	out, err := exec.CommandContext(ctx, binary, input).CombinedOutput()
	if err != nil {
		t.Fatal(err)
	}
	validateNoMatch(t, pattern, string(out), input)
}

func TestGeneratedNestedQuantifierInCaptureLoop(t *testing.T) {
	pattern := `^((?:[ab]{2,4})+){2}$`
	binary := generateAndCompile(t, pattern, syntax.RE2)
	// The first capture must give back a rune so the second can match two.
	runMatch(t, pattern, binary, "ababa", " 1: ba")
}
