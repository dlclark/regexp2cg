package ecmaharness

import (
	"fmt"
	"testing"
	"time"
	"unicode/utf8"

	"github.com/dlclark/regexp2/v2"
)

func TestDecimalEscapes(t *testing.T) {
	for _, tc := range []struct {
		re          *regexp2.Regexp
		match, miss string
	}{
		{regexp2.MustCompile(`^\0$`, regexp2.ECMAScript|regexp2.Unicode), "\x00", "0"},
		{regexp2.MustCompile(`^[\0]$`, regexp2.ECMAScript|regexp2.Unicode), "\x00", "0"},
		{regexp2.MustCompile(`^(a)\1$`, regexp2.ECMAScript|regexp2.Unicode), "aa", "a1"},
		{regexp2.MustCompile(`^(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)\10$`, regexp2.ECMAScript|regexp2.Unicode), "abcdefghijj", "abcdefghija0"},
		{regexp2.MustCompile(`^\10(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)$`, regexp2.ECMAScript|regexp2.Unicode), "abcdefghij", "\babcdefghij"},
		{regexp2.MustCompile(`^\01$`, regexp2.ECMAScript), "\x01", "01"},
		{regexp2.MustCompile(`^[\8]$`, regexp2.ECMAScript), "8", "\b"},
		{regexp2.MustCompile(`^\01$`, regexp2.Unicode), "\x01", "01"},
	} {
		t.Run(tc.re.String()+"/"+tc.match, func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.match), true)
			checkMatch(t, tc.re, []rune(tc.miss), false)
			checkMatch(t, tc.re, nil, false)
		})
	}
}

func TestECMAUnicodeIdentityEscapes(t *testing.T) {
	for _, tc := range []struct {
		re          *regexp2.Regexp
		match, miss string
	}{
		{regexp2.MustCompile(`^\^\$\\\.\*\+\?\(\)\[\]\{\}\|\/$`, regexp2.ECMAScript|regexp2.Unicode), `^$\.*+?()[]{}|/`, "a"},
		{regexp2.MustCompile(`^[\^\$\\\.\*\+\?\(\)\[\]\{\}\|\/\-]+$`, regexp2.ECMAScript|regexp2.Unicode), `^$\.*+?()[]{}|/-`, "a"},
		{regexp2.MustCompile(`^[a\-z]+$`, regexp2.ECMAScript|regexp2.Unicode), "a-z", "b"},
		{regexp2.MustCompile(`^\x23\x20$`, regexp2.ECMAScript|regexp2.Unicode), "# ", "ab"},
		{regexp2.MustCompile(`\Afoo`, regexp2.ECMAScript|regexp2.Unicode), "foo", "xfoo"},
		{regexp2.MustCompile(`\Gfoo`, regexp2.ECMAScript|regexp2.Unicode), "foo", "xfoo"},
		{regexp2.MustCompile(`foo\Z`, regexp2.ECMAScript|regexp2.Unicode), "foo", "foox"},
		{regexp2.MustCompile(`foo\z`, regexp2.ECMAScript|regexp2.Unicode), "foo", "foo\n"},
		{regexp2.MustCompile(`^\x{2}$`, regexp2.ECMAScript), "xx", "x{2}"},
		{regexp2.MustCompile(`^[\x{]$`, regexp2.ECMAScript), "{", "a"},
		{regexp2.MustCompile(`^\#\ \-\_$`, regexp2.ECMAScript), "# -_", "x"},
	} {
		t.Run(tc.re.String()+"/"+tc.match, func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.match), true)
			checkMatch(t, tc.re, []rune(tc.miss), false)
		})
	}
}

func TestMultilineAnchors(t *testing.T) {
	for _, tc := range []struct {
		re    *regexp2.Regexp
		input string
		want  string
		index int // -1 means no match.
	}{
		{regexp2.MustCompile(`^b`, regexp2.ECMAScript|regexp2.Multiline), "a\rb", "b", 2},
		{regexp2.MustCompile(`^b`, regexp2.ECMAScript|regexp2.Unicode|regexp2.Multiline), "a\u2028b", "b", 2},
		{regexp2.MustCompile(`^b`, regexp2.ECMAScript|regexp2.Multiline|regexp2.RightToLeft), "a\u2029b", "b", 2},
		{regexp2.MustCompile(`a$`, regexp2.ECMAScript|regexp2.Multiline), "a\rb", "a", 0},
		{regexp2.MustCompile(`a$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.Multiline), "a\u2028b", "a", 0},
		{regexp2.MustCompile(`a$`, regexp2.ECMAScript|regexp2.Multiline|regexp2.RightToLeft), "a\u2029b", "a", 0},
		{regexp2.MustCompile(`^$`, regexp2.ECMAScript|regexp2.Multiline), "a\r\r\nb", "", 2},
		{regexp2.MustCompile(`^\d+$`, regexp2.ECMAScript|regexp2.Multiline), "x\r\n42\r\ny", "42", 3},
		{regexp2.MustCompile(`^.+$`, regexp2.ECMAScript|regexp2.Multiline), "\u2028abc\u2029", "abc", 1},
		{regexp2.MustCompile(`\r^b`, regexp2.ECMAScript|regexp2.Multiline), "a\rb", "\rb", 1},
		{regexp2.MustCompile(`(?<=^)b`, regexp2.ECMAScript|regexp2.Multiline), "a\u2028b", "b", 2},
		{regexp2.MustCompile(`b(?=$)`, regexp2.ECMAScript|regexp2.Multiline), "b\u2029", "b", 0},
		{regexp2.MustCompile(`\S*^(a|\s*b)c`, regexp2.ECMAScript|regexp2.Multiline), "x\r bc", " bc", 2},
		{regexp2.MustCompile(`\S*^(a|\s*b)c`, regexp2.ECMAScript|regexp2.Unicode|regexp2.Multiline), "x\u2028 bc", " bc", 2},
		{regexp2.MustCompile(`\r*$`, regexp2.ECMAScript|regexp2.Multiline), "\r\rx", "\r", 0},
		{regexp2.MustCompile(`[\r\u2028]*$`, regexp2.ECMAScript|regexp2.Multiline), "\r\u2028x", "\r", 0},
		{regexp2.MustCompile(`^b|a$`, regexp2.Multiline), "a\rb", "", -1},
		{regexp2.MustCompile(`^b|a$`, regexp2.RE2|regexp2.Multiline), "a\u2028b", "", -1},
		{regexp2.MustCompile(`^b|a$`, regexp2.ECMAScript), "a\u2029b", "", -1},
	} {
		t.Run(fmt.Sprintf("%s/%q", tc.re.String(), tc.input), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.input), tc.index >= 0)
			m, err := tc.re.FindStringMatch(tc.input)
			if err != nil {
				t.Fatal(err)
			}
			if tc.index < 0 {
				if m != nil {
					t.Fatalf("got match %q, want no match", m.String())
				}
			} else if m == nil || m.String() != tc.want || m.RuneIndex != tc.index {
				t.Fatalf("got match %v, want %q at rune %d", m, tc.want, tc.index)
			}
		})
	}

	// A failed candidate must advance to the next ECMAScript line start.
	for _, re := range []*regexp2.Regexp{
		regexp2.MustCompile(`^[bc]d`, regexp2.ECMAScript|regexp2.Multiline),
		regexp2.MustCompile(`^[bc]d`, regexp2.ECMAScript|regexp2.Unicode|regexp2.Multiline),
	} {
		checkMatch(t, re, []rune("bxcd"), false)
		for _, separator := range []string{"\n", "\r", "\u2028", "\u2029", "\r\n"} {
			input := "bx" + separator + "cd"
			checkMatch(t, re, []rune(input), true)
			m, err := re.FindStringMatch(input)
			if err != nil || m == nil || m.String() != "cd" || m.RuneIndex != 2+len([]rune(separator)) {
				t.Errorf("/%s/ on %q: got %v, %v; want cd after separator", re.String(), input, m, err)
			}
		}
	}
}

func TestUnicodeControlEscapes(t *testing.T) {
	for _, re := range []*regexp2.Regexp{
		regexp2.MustCompile(`^\cA$`, regexp2.ECMAScript|regexp2.Unicode),
		regexp2.MustCompile(`^[\cA]$`, regexp2.ECMAScript|regexp2.Unicode),
	} {
		checkMatch(t, re, []rune{1}, true)
		checkMatch(t, re, []rune("cA"), false)
	}
}

func TestECMAWordBoundaries(t *testing.T) {
	for _, tc := range []struct {
		re    *regexp2.Regexp
		input string
		want  bool
	}{
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript), "é", false},
		{regexp2.MustCompile(`\B`, regexp2.ECMAScript), "é", true},
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript|regexp2.Unicode), "K", false},
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript|regexp2.IgnoreCase), "ſ", false},
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "K", true},
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "é", false},
		{regexp2.MustCompile(`(?i:\b)`, regexp2.ECMAScript|regexp2.Unicode), "K", true},
		{regexp2.MustCompile(`(?iu:\B)`, regexp2.ECMAScript), "ſ", false},
		{regexp2.MustCompile(`(?-i:\b)`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "K", false},
		{regexp2.MustCompile(`(?-u:\b)`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "ſ", false},
		{regexp2.MustCompile(`\b`, regexp2.ECMAScript|regexp2.RightToLeft), "é", false},
		{regexp2.MustCompile(`a+\b`, regexp2.ECMAScript), "aaé", true},
		{regexp2.MustCompile(`\b`), "é", true},
	} {
		t.Run(fmt.Sprintf("%s/%q", tc.re.String(), tc.input), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.input), tc.want)
		})
	}
}

func TestBackreferenceCaseFolding(t *testing.T) {
	for _, tc := range []struct {
		re    *regexp2.Regexp
		input string
		want  bool
	}{
		{regexp2.MustCompile(`^(s)\1$`, regexp2.IgnoreCase), "sſ", true},
		{regexp2.MustCompile(`^(Σ)\1$`, regexp2.IgnoreCase), "Σς", true},
		{regexp2.MustCompile(`^(s)\1$`, regexp2.RE2|regexp2.IgnoreCase), "sſ", true},
		{regexp2.MustCompile(`^(k)\1$`, regexp2.ECMAScript|regexp2.IgnoreCase), "kK", false},
		{regexp2.MustCompile(`^(Σ)\1$`, regexp2.ECMAScript|regexp2.IgnoreCase), "Σς", true},
		{regexp2.MustCompile(`^(k)\1$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "kK", true},
		{regexp2.MustCompile(`^\1(s)$`, regexp2.IgnoreCase|regexp2.RightToLeft), "ſs", true},
		{regexp2.MustCompile(`^\1(k)$`, regexp2.ECMAScript|regexp2.IgnoreCase|regexp2.RightToLeft), "Kk", false},
		{regexp2.MustCompile(`^(s)(?i:\1)$`), "sſ", true},
		{regexp2.MustCompile(`^(?i:(s))\1$`), "sſ", false},
		{regexp2.MustCompile(`^(s)(?-i:\1)$`, regexp2.IgnoreCase), "sſ", false},
		{regexp2.MustCompile(`^(a*)\1$`, regexp2.IgnoreCase), "", true},
		{regexp2.MustCompile(`^(s)\1+$`, regexp2.IgnoreCase), "sſS", true},
		{regexp2.MustCompile(`^(.+?)\1$`, regexp2.IgnoreCase), "sΣſς", true},
	} {
		t.Run(fmt.Sprintf("%s/%q", tc.re.String(), tc.input), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.input), tc.want)
		})
	}
}

func TestBackreferenceFastPaths(t *testing.T) {
	for _, mode := range []struct {
		name   string
		re     *regexp2.Regexp
		legacy bool
	}{
		{"default", regexp2.MustCompile(`^([\s\S]*)#\1$`, regexp2.IgnoreCase), false},
		{"legacy", regexp2.MustCompile(`^([\s\S]*)#\1$`, regexp2.ECMAScript|regexp2.IgnoreCase), true},
		{"unicode", regexp2.MustCompile(`^([\s\S]*)#\1$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), false},
		{"right to left", regexp2.MustCompile(`^\1#([\s\S]*)$`, regexp2.IgnoreCase|regexp2.RightToLeft), false},
		{"legacy right to left", regexp2.MustCompile(`^\1#([\s\S]*)$`, regexp2.ECMAScript|regexp2.IgnoreCase|regexp2.RightToLeft), true},
	} {
		t.Run(mode.name, func(t *testing.T) {
			for _, tc := range []struct {
				left, right string
				want        bool
				unicodeOnly bool
			}{
				{"", "", true, false},
				{"aZ09_@", "aZ09_@", true, false},
				{"aZ09_@", "Az09_@", true, false},
				{"A[", "a{", false, false},
				{"@", "`", false, false},
				{"9", "8", false, false},
				{"Σé𐐀", "Σé𐐀", true, false},
				{"Σ", "ς", true, false},
				{"s", "ſ", true, true},
				{"k", "K", true, true},
				{"i", "İ", false, false},
				{"I", "ı", false, false},
				{"ß", "ẞ", true, true},
				{"𐐀", "𐐨", true, true},
				{"ß", "ss", false, false},
				{"AbΣs!", "aBςſ!", true, true},
				{"AbΣ!", "aBς?", false, false},
			} {
				want := tc.want && !(mode.legacy && tc.unicodeOnly)
				// Exercise both ASCII/non-ASCII operand orders and mixed prefixes.
				for _, input := range []string{tc.left + "#" + tc.right, tc.right + "#" + tc.left} {
					checkMatch(t, mode.re, []rune(input), want)
				}
			}
		})
	}
}

func TestOrdinalASCIIComparisons(t *testing.T) {
	// Combining ASCII sets into one comparison must not admit non-ASCII folds.
	for _, tc := range []struct {
		re      *regexp2.Regexp
		yes, no string
	}{
		{regexp2.MustCompile(`^ak$`, regexp2.ECMAScript|regexp2.IgnoreCase), "AK", "aK"},
		{regexp2.MustCompile(`^(?i:ak)$`, regexp2.ECMAScript), "AK", "aK"},
		{regexp2.MustCompile(`^1ak$`, regexp2.ECMAScript|regexp2.IgnoreCase), "1AK", "1aK"},
		{regexp2.MustCompile(`^[Aa][Kk]$`), "Ak", "aK"},
		{regexp2.MustCompile(`^ai$`, regexp2.IgnoreCase), "AI", "aİ"},
	} {
		t.Run(tc.re.String(), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.yes), true)
			checkMatch(t, tc.re, []rune(tc.no), false)
		})
	}
}

func TestUnicodeSurrogatePairs(t *testing.T) {
	for _, tc := range []struct {
		re      *regexp2.Regexp
		yes, no string
	}{
		{regexp2.MustCompile(`^\uD83D\uDE00{2}$`, regexp2.ECMAScript|regexp2.Unicode), "😀😀", "😀"},
		{regexp2.MustCompile(`^[\uD83D\uDE00-\uD83D\uDE01]$`, regexp2.ECMAScript|regexp2.Unicode), "😁", "😂"},
		{regexp2.MustCompile(`(?<=\uD83D\uDE00)a`, regexp2.ECMAScript|regexp2.Unicode), "😀a", "😁a"},
		{regexp2.MustCompile(`^(\uD83D\uDE00)\1$`, regexp2.ECMAScript|regexp2.Unicode), "😀😀", "😀😁"},
	} {
		t.Run(tc.re.String(), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.yes), true)
			checkMatch(t, tc.re, []rune(tc.no), false)
		})
	}
}

func TestSurrogateCodeUnits(t *testing.T) {
	// Without the Unicode flag each UTF-16 code unit is a separate rune.
	for _, tc := range []struct {
		re      *regexp2.Regexp
		yes, no []rune
	}{
		{regexp2.MustCompile(`ab\ud83d`, regexp2.ECMAScript), []rune{'a', 'b', 0xd83d}, []rune{'a', 'b', utf8.RuneError}},
		{regexp2.MustCompile(`\ude00ab`, regexp2.RightToLeft), []rune{0xde00, 'a', 'b'}, []rune{0xd83d, 'a', 'b'}},
		{regexp2.MustCompile(`^\ud83d{2}$`, regexp2.ECMAScript), []rune{0xd83d, 0xd83d}, []rune{utf8.RuneError, utf8.RuneError}},
		{regexp2.MustCompile(`[acegi\ud83d]`), []rune{0xd83d}, []rune{utf8.RuneError}},
		{regexp2.MustCompile(`^.*[\ud83d\ude00]$`), []rune{'a', 0xde00}, []rune{'a', 0xd83e}},
		{regexp2.MustCompile(`^.*%\ud83d$`), []rune{'a', '%', 0xd83d}, []rune{'a', '%', 0xde00}},
		{regexp2.MustCompile(`^[%acegi\ud83d]+$`), []rune{'%', 0xd83d}, []rune{'%', 0xde00}},
	} {
		t.Run(tc.re.String(), func(t *testing.T) {
			checkMatch(t, tc.re, tc.yes, true)
			checkMatch(t, tc.re, tc.no, false)
		})
	}
}

func TestBorrowedMatchCaptures(t *testing.T) {
	re := regexp2.MustCompile(`(?<5>a)?b`)
	input := []rune("ab b")
	calls := 0
	err := re.FindRunesMatches(input, -1, func(view regexp2.MatchView) bool {
		if view.GroupCount() != 2 {
			t.Errorf("GroupCount = %d, want 2", view.GroupCount())
		}
		index, length, ok := view.GroupRange(5)
		if calls == 0 {
			if !ok || index != 0 || length != 1 {
				t.Errorf("first group 5 = (%d, %d, %v), want (0, 1, true)", index, length, ok)
			}
		} else if ok {
			t.Error("second match retained the first match's optional capture")
		}
		calls++
		return true
	})
	if err != nil || calls != 2 {
		t.Fatalf("iteration: calls = %d, err = %v; want 2, nil", calls, err)
	}
	m, err := re.FindRunesMatch(input)
	if err != nil || m == nil {
		t.Fatalf("FindRunesMatch = %v, %v; want a match", m, err)
	}
	if name := m.GroupByNumber(5).Name; name != "5" {
		t.Errorf("sparse group name = %q, want 5", name)
	}
}

func TestQuantifiedCaptures(t *testing.T) {
	// ECMAScript RepeatMatcher clears captures before each repetition and
	// rejects optional empty iterations. Check both full and quick executors.
	for _, tc := range []struct {
		name  string
		re    *regexp2.Regexp
		input string
		// nil means no match; each group lists its complete capture history.
		captures [][]string
	}{
		{"cleared backreference", regexp2.MustCompile(`^(a(b)?)+\2$`, regexp2.ECMAScript|regexp2.Unicode), "aba", [][]string{{"aba"}, {"a"}, nil}},
		{"stale backreference rejected", regexp2.MustCompile(`^(a(b)?)+\2$`, regexp2.ECMAScript|regexp2.Unicode), "abab", nil},
		{"optional capture", regexp2.MustCompile(`^(a(b)?)+$`, regexp2.ECMAScript), "aba", [][]string{{"aba"}, {"a"}, nil}},
		{"backtracking restores captures", regexp2.MustCompile(`^(a(b)?)+a\2$`, regexp2.ECMAScript), "abab", [][]string{{"abab"}, {"ab"}, {"b"}}},
		{"lookahead restores captures", regexp2.MustCompile(`^(?:(?=(a(b)?))\1)+a\2$`, regexp2.ECMAScript), "abab", [][]string{{"abab"}, {"ab"}, {"b"}}},
		{"atomic group restores captures", regexp2.MustCompile(`^(?:(?>(a(b)?))|c)+a\2$`, regexp2.ECMAScript), "abab", [][]string{{"abab"}, {"ab"}, {"b"}}},
		{"greedy empty iteration rejected", regexp2.MustCompile(`^(a?)*$`, regexp2.ECMAScript), "a", [][]string{{"a"}, {"a"}}},
		{"zero repetitions", regexp2.MustCompile(`^(a?)*$`, regexp2.ECMAScript), "", [][]string{{""}, nil}},
		{"lazy empty iteration rejected", regexp2.MustCompile(`^(a?)+?$`, regexp2.ECMAScript), "a", [][]string{{"a"}, {"a"}}},
		{"lazy empty iteration failure", regexp2.MustCompile(`^(a?)*?\1$`, regexp2.ECMAScript), "a", nil},
		{"greedy retries after required empty", regexp2.MustCompile(`^(a??)+\1$`, regexp2.ECMAScript), "aa", [][]string{{"aa"}, {"a"}}},
		{"lazy retries after required empty", regexp2.MustCompile(`^(a??)+?\1$`, regexp2.ECMAScript), "aa", [][]string{{"aa"}, {"a"}}},
		{"required empty repetition", regexp2.MustCompile(`^(a?)+?$`, regexp2.ECMAScript), "", [][]string{{""}, {""}}},
		{"bounded required empty repetition", regexp2.MustCompile(`^(a?){2,3}$`, regexp2.ECMAScript), "a", [][]string{{"a"}, {""}}},
		{"single named capture", regexp2.MustCompile(`^(?:(?<x>a)|b)+$`, regexp2.ECMAScript), "ab", [][]string{{"ab"}, nil}},
		{"nullable branch retries", regexp2.MustCompile(`^(a?b??)*$`, regexp2.ECMAScript), "ab", [][]string{{"ab"}, {"b"}}},
		{"optional lookahead rejected", regexp2.MustCompile(`(?:(?=(abc)))?a`, regexp2.ECMAScript), "abc", [][]string{{"a"}, nil}},
		{"non-ECMA capture history", regexp2.MustCompile(`^(a(b)?)+$`), "aba", [][]string{{"aba"}, {"ab", "a"}, {"b"}}},
		{"non-ECMA backreference", regexp2.MustCompile(`^(a(b)?)+\2$`), "abab", [][]string{{"abab"}, {"ab", "a"}, {"b"}}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			tc.re.MatchTimeout = time.Second
			checkMatch(t, tc.re, []rune(tc.input), tc.captures != nil)
			m, err := tc.re.FindStringMatch(tc.input)
			if err != nil {
				t.Fatal(err)
			}
			if tc.captures == nil {
				return // checkMatch already verified that there is no match.
			}
			if m == nil {
				t.Fatal("expected match")
			}
			groups := m.Groups()
			if len(groups) != len(tc.captures) {
				t.Fatalf("got %d groups, want %d", len(groups), len(tc.captures))
			}
			for i, want := range tc.captures {
				got := groups[i].Captures
				if len(got) != len(want) {
					t.Errorf("group %d has %d captures, want %v", i, len(got), want)
					continue
				}
				for j, capture := range got {
					if capture.String() != want[j] {
						t.Errorf("group %d capture %d = %q, want %q", i, j, capture.String(), want[j])
					}
				}
			}
		})
	}
}

// Calls remain inside tests so they run after the generated engines register.
func TestPropertyLoopBounds(t *testing.T) {
	for _, re := range []*regexp2.Regexp{
		regexp2.MustCompile(`\P{sc=Hira}+`, regexp2.ECMAScript|regexp2.Unicode),
		regexp2.MustCompile(`\P{sc=Hira}?`, regexp2.ECMAScript|regexp2.Unicode),
		regexp2.MustCompile(`\P{sc=Hira}+`, regexp2.ECMAScript|regexp2.Unicode|regexp2.RightToLeft),
	} {
		t.Run(re.String(), func(t *testing.T) {
			checkMatch(t, re, []rune("a"), true)
		})
	}
}

func TestPropertyRangeBounds(t *testing.T) {
	positive := regexp2.MustCompile(`^\p{sc=Khudawadi}$`, regexp2.ECMAScript|regexp2.Unicode)
	negative := regexp2.MustCompile(`^[^\p{sc=Khudawadi}]$`, regexp2.ECMAScript|regexp2.Unicode)
	for _, tc := range []struct {
		ch   rune
		want bool
	}{
		{'a', false},
		{0x112af, false},
		{0x112b0, true},
		{0x112ea, true},
		{0x112eb, false},
		{0x112f0, true},
		{0x112f9, true},
		{0x112fa, false},
	} {
		checkMatch(t, positive, []rune{tc.ch}, tc.want)
		checkMatch(t, negative, []rune{tc.ch}, !tc.want)
	}
}

func TestPropertyASCIIBoundary(t *testing.T) {
	re := regexp2.MustCompile(`^\P{L}$`, regexp2.ECMAScript|regexp2.Unicode)
	for _, ch := range []rune{0x7e, 0x7f, 0x80} {
		checkMatch(t, re, []rune{ch}, true)
	}
	checkMatch(t, re, []rune("a"), false)
}

func TestSurrogateProperty(t *testing.T) {
	for _, re := range []*regexp2.Regexp{
		regexp2.MustCompile(`^\p{Surrogate}$`, regexp2.ECMAScript|regexp2.Unicode),
		regexp2.MustCompile(`\p{Surrogate}+`, regexp2.ECMAScript|regexp2.Unicode),
		regexp2.MustCompile(`\p{Surrogate}+`, regexp2.ECMAScript|regexp2.Unicode|regexp2.RightToLeft),
	} {
		t.Run(re.String(), func(t *testing.T) {
			for _, ch := range []rune{0xd800, 0xdfff} {
				checkMatch(t, re, []rune{ch}, true)
			}
			for _, ch := range []rune{0xd7ff, 0xe000, utf8.RuneError} {
				checkMatch(t, re, []rune{ch}, false)
			}
			checkMatch(t, re, []rune("ab"), false)
		})
	}
	negative := regexp2.MustCompile(`^\P{Surrogate}$`, regexp2.ECMAScript|regexp2.Unicode)
	checkMatch(t, negative, []rune{0xd800}, false)
	checkMatch(t, negative, []rune{utf8.RuneError}, true)
}

func TestPropertyComposition(t *testing.T) {
	for _, tc := range []struct {
		re      *regexp2.Regexp
		yes, no string
	}{
		{regexp2.MustCompile(`^\p{scx=Hira}$`, regexp2.ECMAScript|regexp2.Unicode), "ー", "a"},
		{regexp2.MustCompile(`^\p{sc=Hira}$`, regexp2.ECMAScript|regexp2.Unicode), "あ", "ー"},
		{regexp2.MustCompile(`^\p{scx=Common}$`, regexp2.ECMAScript|regexp2.Unicode), ".", "ー"},
		{regexp2.MustCompile(`^[\P{L}\p{sc=Greek}]+$`, regexp2.ECMAScript|regexp2.Unicode), "1α!", "1a!"},
		{regexp2.MustCompile(`^[\p{Ll}\p{Emoji}]+$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "AΣ😀", "AΣ!"},
		// /u complements the property before folding. Negating the whole class
		// after folding has different behavior.
		{regexp2.MustCompile(`^\P{Lowercase_Letter}$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "a", "ı"},
		{regexp2.MustCompile(`^\P{Lowercase_Letter}$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "İ", "ı"},
		{regexp2.MustCompile(`^[^\p{Lowercase_Letter}]$`, regexp2.ECMAScript|regexp2.Unicode|regexp2.IgnoreCase), "!", "a"},
	} {
		t.Run(tc.re.String(), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.yes), true)
			checkMatch(t, tc.re, []rune(tc.no), false)
		})
	}
}

func TestEscapedGroupNames(t *testing.T) {
	for _, re := range []*regexp2.Regexp{
		regexp2.MustCompile(`(?<\u{1D49C}>a)\k<\u{1D49C}>`, regexp2.ECMAScript),
		regexp2.MustCompile(`(?<\uD835\uDC9C>a)\k<\uD835\uDC9C>`, regexp2.ECMAScript),
		regexp2.MustCompile(`(?<\uD835\uDC9C>a)\k<\u{1D49C}>`, regexp2.ECMAScript|regexp2.Unicode),
	} {
		t.Run(re.String(), func(t *testing.T) {
			checkMatch(t, re, []rune("aa"), true)
			checkMatch(t, re, []rune("ab"), false)
			match, err := re.FindStringMatch("aa")
			if err != nil || match == nil {
				t.Fatalf("FindStringMatch: %v, %v", match, err)
			}
			if group := match.GroupByName("\U0001D49C"); group == nil || group.String() != "a" {
				t.Fatalf("decoded group name: %v; want capture a", group)
			}
		})
	}
}

func TestLegacyECMALookaheadQuantifier(t *testing.T) {
	re := regexp2.MustCompile(`(?=a)*a`, regexp2.ECMAScript)
	checkMatch(t, re, []rune("a"), true)
	checkMatch(t, re, []rune("b"), false)
}

func checkMatch(t *testing.T, re *regexp2.Regexp, input []rune, want bool) {
	t.Helper()
	if got, err := re.MatchRunes(input); err != nil || got != want {
		t.Errorf("%s.MatchRunes(%U) = %v, %v; want %v", re, input, got, err, want)
	}
	if got, err := re.FindRunesMatch(input); err != nil || (got != nil) != want {
		t.Errorf("%s.FindRunesMatch(%U) = %v, %v; want match %v", re, input, got, err, want)
	}
	for _, ch := range input {
		if !utf8.ValidRune(ch) {
			return // Strings cannot represent surrogate code points.
		}
	}
	if got, err := re.MatchString(string(input)); err != nil || got != want {
		t.Errorf("%s.MatchString(%q) = %v, %v; want %v", re, string(input), got, err, want)
	}
	if got, err := re.FindStringMatch(string(input)); err != nil || (got != nil) != want {
		t.Errorf("%s.FindStringMatch(%q) = %v, %v; want match %v", re, string(input), got, err, want)
	}
}

func TestDuplicateNamesBoolean(t *testing.T) {
	// Extends Test262 boolean matching coverage to nested and nullable loops
	// and individual numeric references in generated quick matchers:
	// https://github.com/tc39/test262/blob/main/test/built-ins/RegExp/named-groups/duplicate-names-test.js
	for _, tc := range []struct {
		re      *regexp2.Regexp
		yes, no string
	}{
		{regexp2.MustCompile(`^(?:(?<x>a)|(?<x>b))+$`, regexp2.ECMAScript), "ab", "abc"},
		{regexp2.MustCompile(`^(?:(?<x>a)|(?<x>b))+\2$`, regexp2.ECMAScript), "abb", "ab"},
		{regexp2.MustCompile(`^(?:(?<x>a)|(?<x>b))+?\1$`, regexp2.ECMAScript), "baa", "ba"},
		{regexp2.MustCompile(`^(?:(?:(?<x>a)|(?<x>b))+|c)+\2$`, regexp2.ECMAScript), "abc", "ab"},
		{regexp2.MustCompile(`^(?:(?<x>a)|(?<x>b)?)*?\k<x>$`, regexp2.ECMAScript), "bb", "b"},
	} {
		t.Run(tc.re.String(), func(t *testing.T) {
			checkMatch(t, tc.re, []rune(tc.yes), true)
			checkMatch(t, tc.re, []rune(tc.no), false)
		})
	}
}
