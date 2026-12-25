use crate::md_elem::elem::*;
use crate::md_elem::inline_regex_replace::{regex_replace_inlines, RegexReplaceError, Replaced};
use crate::md_elem::*;
use crate::select::{MatchReplace, Matcher, SelectError};
use fancy_regex::{Regex, RegexBuilder};
use std::borrow::Cow;

#[derive(Debug)]
pub(crate) struct StringMatcher {
    re: std::result::Result<Regex, StringMatchError>,
    replacement: Option<String>,
}

#[derive(Clone, Debug)]
pub(crate) enum StringMatchError {
    RegexError(Box<fancy_regex::Error>),
    ReplaceError(RegexReplaceError),
}

#[must_use]
pub(crate) enum StringMatch<'a> {
    NoMatch(String),
    Match(String, Option<(&'a Regex, &'a str)>),
}

impl StringMatchError {
    pub(crate) fn to_select_error(&self, selector_name: &str) -> SelectError {
        let message = match self {
            StringMatchError::RegexError(err) => format!("regex evaluation error in {selector_name} selector: {err}"),
            StringMatchError::ReplaceError(err) => {
                format!("regex replacement error in {selector_name} selector: {err}")
            }
        };
        SelectError::new(message)
    }
}

impl PartialEq for StringMatcher {
    fn eq(&self, other: &Self) -> bool {
        self.re.as_ref().ok().map(|r| r.as_str()) == other.re.as_ref().ok().map(|r| r.as_str())
            && self.replacement == other.replacement
    }
}

impl StringMatcher {
    pub(crate) fn match_replace(&self, haystack: String) -> Result<StringMatch<'_>, StringMatchError> {
        let re = self.re.as_ref().map_err(|e| e.clone())?;
        match re.is_match(&haystack) {
            Ok(is_match) => Ok(if is_match {
                let replacement = self.replacement.as_ref().map(|r| (re, r.as_str()));
                StringMatch::Match(haystack, replacement)
            } else {
                StringMatch::NoMatch(haystack)
            }),
            Err(e) => Err(StringMatchError::RegexError(Box::new(e))),
        }
    }

    pub(crate) fn match_replace_string(&self, haystack: String) -> Result<Replaced<String>, StringMatchError> {
        let ok = match self.match_replace(haystack)? {
            StringMatch::NoMatch(orig) => Replaced {
                item: orig,
                matched_any: false,
            },
            StringMatch::Match(orig, None) => Replaced {
                item: orig,
                matched_any: true,
            },
            StringMatch::Match(orig, Some((pattern, replace_str))) => {
                let replaced_str = match pattern.replace_all(&orig, replace_str) {
                    Cow::Borrowed(_) => orig, // the borrowed value must be the orig, so no need to clone it
                    Cow::Owned(s) => s,
                };
                Replaced {
                    item: replaced_str,
                    matched_any: true,
                }
            }
        };
        Ok(ok)
    }

    pub(crate) fn match_replace_inlines(
        &self,
        haystack: Vec<Inline>,
    ) -> Result<Replaced<Vec<Inline>>, StringMatchError> {
        let re = self.re.as_ref().map_err(|e| e.clone())?;
        let inline_replacements =
            regex_replace_inlines(haystack, re, self.replacement.as_deref()).map_err(StringMatchError::ReplaceError)?;
        Ok(inline_replacements)
    }

    pub(crate) fn match_replace_any(
        &self,
        mut haystack: Vec<MdElem>,
    ) -> Result<Replaced<Vec<MdElem>>, StringMatchError> {
        let mut matched_any = false;

        for item in &mut haystack {
            let blank_elem = MdElem::Doc(Vec::new());
            let item_to_replace = std::mem::replace(item, blank_elem);
            let replaced = self.match_replace_node(item_to_replace)?;
            matched_any |= replaced.matched_any;
            let _ = std::mem::replace(item, replaced.item);
        }
        Ok(Replaced {
            item: haystack,
            matched_any,
        })
    }

    fn match_replace_node(&self, node: MdElem) -> Result<Replaced<MdElem>, StringMatchError> {
        match node {
            MdElem::Doc(elems) => {
                let replaced = self.match_replace_any(elems)?;
                Ok(Replaced {
                    item: MdElem::Doc(replaced.item),
                    matched_any: replaced.matched_any,
                })
            }
            MdElem::BlockQuote(block) => {
                let replaced = self.match_replace_any(block.body)?;
                Ok(Replaced {
                    item: MdElem::BlockQuote(BlockQuote { body: replaced.item }),
                    matched_any: replaced.matched_any,
                })
            }
            MdElem::List(mut list) => {
                let mut matched_any = false;
                for item in &mut list.items {
                    let contents = std::mem::take(&mut item.item);
                    let replaced = self.match_replace_any(contents)?;
                    matched_any |= replaced.matched_any;
                    item.item = replaced.item;
                }
                Ok(Replaced {
                    item: MdElem::List(list),
                    matched_any,
                })
            }
            MdElem::Section(section) => {
                let replaced_title = self.match_replace_inlines(section.title)?;
                let replaced_body = self.match_replace_any(section.body)?;
                Ok(Replaced {
                    item: MdElem::Section(Section {
                        title: replaced_title.item,
                        body: replaced_body.item,
                        depth: section.depth,
                    }),
                    matched_any: replaced_title.matched_any || replaced_body.matched_any,
                })
            }
            MdElem::Paragraph(p) => {
                let replaced = self.match_replace_inlines(p.body)?;
                Ok(Replaced {
                    item: MdElem::Paragraph(Paragraph { body: replaced.item }),
                    matched_any: replaced.matched_any,
                })
            }
            MdElem::Table(mut table) => {
                let mut matched_any = false;

                for row in &mut table.rows {
                    for cell in row {
                        let mut replaced = self.match_replace_inlines(std::mem::take(cell))?;
                        matched_any |= replaced.matched_any;
                        std::mem::swap(cell, &mut replaced.item);
                        // TODO -- optimization: if the replacement is None, we can break out of both loops early
                    }
                }
                Ok(Replaced {
                    item: MdElem::Table(table),
                    matched_any,
                })
            }
            MdElem::Inline(inline) => {
                let mut replaced = self.match_replace_inlines(vec![inline])?;
                let item = match replaced.item.len() {
                    // A replacement can remove all of the inline's text, which leaves no inline at all.
                    0 => MdElem::Inline(Inline::Text(Text {
                        variant: TextVariant::Plain,
                        value: String::new(),
                    })),
                    1 => MdElem::Inline(replaced.item.pop().expect("one element")),
                    _ => MdElem::Doc(replaced.item.into_iter().map(MdElem::Inline).collect()),
                };
                Ok(Replaced {
                    item,
                    matched_any: replaced.matched_any,
                })
            }
            MdElem::BlockHtml(html) => {
                let replaced = self.match_replace_string(html.value)?;
                Ok(Replaced {
                    item: MdElem::BlockHtml(BlockHtml { value: replaced.item }),
                    matched_any: replaced.matched_any,
                })
            }

            // Base cases: these don't recurse, so we say the StringMatcher doesn't match them. A Selector still may,
            // but that's Selector-specific logic, not StringMatcher logic.
            MdElem::ThematicBreak | MdElem::CodeBlock(_) | MdElem::FrontMatter(_) => Ok(Replaced {
                item: node,
                matched_any: false,
            }),
        }
    }

    fn re_for_any() -> Regex {
        Regex::new(".*").expect("internal error")
    }

    fn re_for_regex(re: Regex) -> Regex {
        re
    }

    fn re_from_text(
        text: String,
        case_sensitive: bool,
        anchor_start: bool,
        anchor_end: bool,
        size_limit: Option<usize>,
    ) -> std::result::Result<Regex, fancy_regex::Error> {
        let mut pattern = String::with_capacity(text.len() + 10); // +10 for modifiers, escapes, etc
        if !case_sensitive && !text.is_empty() {
            // (is_empty isn't necessary, just makes for a cleaner regex)
            pattern.push_str("(?i)");
        }
        if anchor_start {
            pattern.push('^');
        }
        pattern.push_str(&fancy_regex::escape(&text));
        if anchor_end {
            pattern.push('$');
        }

        let mut builder = RegexBuilder::new(&pattern);
        if let Some(limit) = size_limit {
            builder.delegate_size_limit(limit);
        }
        builder.build()
    }
}

impl From<MatchReplace> for StringMatcher {
    fn from(value: MatchReplace) -> Self {
        let MatchReplace { matcher, replacement } = value;
        let re = match matcher {
            Matcher::Text {
                case_sensitive,
                anchor_start,
                text,
                anchor_end,
            } => Self::re_from_text(text, case_sensitive, anchor_start, anchor_end, None)
                .map_err(|err| StringMatchError::RegexError(Box::new(err))),
            Matcher::Regex(re) => Ok(Self::re_for_regex(re.re)),
            Matcher::Any { .. } => Ok(Self::re_for_any()),
        };
        Self { re, replacement }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::query::{ParseError, StringVariant};
    use std::str::FromStr;

    /// PartialEq implementation for StringMatchError. This is only available in tests, so that we don't expose the
    /// brittle handling of our `RegexError` variant.
    impl PartialEq for StringMatchError {
        fn eq(&self, other: &Self) -> bool {
            match (self, other) {
                (StringMatchError::RegexError(_), StringMatchError::RegexError(_)) => {
                    // We can't compare fancy_regex::Error instances, so we'll consider them equal
                    // if they're both RegexError variants. This is sufficient for our testing needs.
                    true
                }
                (StringMatchError::ReplaceError(left), StringMatchError::ReplaceError(right)) => left == right,
                _ => false,
            }
        }
    }

    #[test]
    fn bareword() {
        parse_and_check("hello", re_insensitive("hello"), "");
        parse_and_check("hello ", re_insensitive("hello"), "");
        parse_and_check("hello / goodbye", re_insensitive("hello / goodbye"), "");
        parse_and_check("hello| goodbye", re_insensitive("hello"), "| goodbye");
        parse_and_check("hello | goodbye", re_insensitive("hello"), "| goodbye");
        parse_and_check_with(
            StringVariant::AngleBracket,
            "foo> rest",
            re_insensitive("foo"),
            "> rest",
        );
    }

    #[test]
    fn bareword_anchor_start() {
        let m = parse_and_check("^ hello |after", re_insensitive("^hello"), "|after");
        assert!(!m.matches("pre hello").unwrap());
        assert!(m.matches("hello").unwrap());
        assert!(m.matches("hello post").unwrap());
    }

    #[test]
    fn bareword_anchor_end() {
        let m = parse_and_check(" hello $ |after", re_insensitive("hello$"), "|after");
        assert!(m.matches("pre hello").unwrap());
        assert!(m.matches("hello").unwrap());
        assert!(!m.matches("hello post").unwrap());
    }

    #[test]
    fn only_starting_anchor() {
        parse_and_check("^ |", StringMatcher::re_for_any(), "^ |");
        parse_and_check("^", StringMatcher::re_for_any(), "^");
    }

    #[test]
    fn only_ending_anchor() {
        parse_and_check("$ |", StringMatcher::re_for_any(), "$ |");
        parse_and_check("$", StringMatcher::re_for_any(), "$");
    }

    #[test]
    fn only_both_anchors() {
        let matcher = parse_and_check("^$ |after", re("^$"), "|after");
        assert!(matcher.matches("").unwrap());
        assert!(!matcher.matches("x").unwrap());
        assert!(!matcher.matches("\n").unwrap());

        parse_and_check("^  $ |after", re("^$"), "|after");
    }

    #[test]
    fn bareword_case_sensitivity() {
        let m = parse_and_check("hello", re_insensitive("hello"), "");
        assert!(m.matches("hello").unwrap());
        assert!(m.matches("HELLO").unwrap());
    }

    #[test]
    fn quoted_case_sensitivity() {
        let m = parse_and_check("'hello'", re("hello"), "");
        assert!(m.matches("hello").unwrap());
        assert!(!m.matches("HELLO").unwrap());
    }

    #[test]
    fn quoted_anchor_start() {
        let m = parse_and_check("^'hello'", re("^hello"), "");
        assert!(!m.matches("pre hello").unwrap());
        assert!(m.matches("hello").unwrap());
        assert!(m.matches("hello post").unwrap());
    }

    #[test]
    fn quoted_anchor_end() {
        let m = parse_and_check("'hello'$", re("hello$"), "");
        assert!(m.matches("pre hello").unwrap());
        assert!(m.matches("hello").unwrap());
        assert!(!m.matches("hello post").unwrap());
    }

    #[test]
    fn anchor_whitespace() {
        parse_and_check("^foo", re("(?i)^foo"), "");
        parse_and_check("^     foo", re("(?i)^foo"), "");
        parse_and_check("^   'foo'", re("^foo"), "");

        parse_and_check("bar$", re("(?i)bar$"), "");
        parse_and_check("bar     $", re("(?i)bar$"), "");
        parse_and_check("'bar'   $", re("bar$"), "");

        parse_and_check("^  foobar  $  ", re("(?i)^foobar$"), "");
    }

    #[test]
    fn bareword_regex_char() {
        let m = parse_and_check("hello.world", re_insensitive("hello\\.world"), "");
        assert!(m.matches("hello.world").unwrap());
        assert!(!m.matches("hello world").unwrap()); // the period is _not_ a regex any
    }

    #[test]
    fn bareword_end_delimiters() {
        parse_and_check_with(
            StringVariant::AngleBracket,
            "hello>world",
            re_insensitive("hello"),
            ">world",
        );

        // "$" is always an end delimiter
        parse_and_check_with(
            StringVariant::AngleBracket,
            "hello$world",
            re_insensitive("hello$"),
            "world", // note: the dollar sign got consumed, since it's part of the string
        );
    }

    /// Checks double-quoted string.
    ///
    /// Specifically:
    /// - single quotes can appear escaped or unescaped
    /// - double quotes must be escaped
    /// - \r, \n, \t
    /// - unicode code points
    #[test]
    fn double_quoted_string() {
        parse_and_check(
            r#" "hello world's ☃ \' \" \` \r \n \t says \"\u{2603}\" to me"_"#,
            re("hello world's ☃ ' \" ' \r \n \t says \"☃\" to me"),
            "_",
        );
    }

    /// Checks double-quoted string.
    ///
    /// See [double_quoted_string], except that _double_ quotes may be unescaped, and single quotes must be escaped.
    #[test]
    fn single_quoted_string() {
        parse_and_check(
            r#" 'hello world\'s ☃ \' \" \` \r \n \t says "\u{2603}" to me'_"#,
            re("hello world's ☃ ' \" ' \r \n \t says \"☃\" to me"),
            "_",
        );
    }

    #[test]
    fn quote_errs() {
        expect_empty(r#"" "#);
        expect_empty(r#"' "#);
        expect_empty(r#"'\"#);
        expect_empty(r#""\x" "#);
        expect_empty(r#""\u2603" "#);
        expect_empty(r#""\u{}" "#);
        expect_empty(r#""\u{12345678}" "#); // out of range
        expect_empty(r#""\u{snowman}" "#);
        expect_empty(r#""\u{2603"#);
    }

    //noinspection RegExpSingleCharAlternation (for the "(a|b)" case)
    #[test]
    fn regex() {
        parse_and_check(r#"/foo/"#, StringMatcher::re_for_regex(Regex::new("foo").unwrap()), "");
        parse_and_check(
            r#"/foo /"#,
            StringMatcher::re_for_regex(Regex::new("foo ").unwrap()),
            "",
        );
        parse_and_check(
            r#"/foo/bar"#,
            StringMatcher::re_for_regex(Regex::new("foo").unwrap()),
            "bar",
        );
        parse_and_check(r#"//"#, StringMatcher::re_for_regex(Regex::new("").unwrap()), "");
        parse_and_check(
            r#"/(a|b)/"#,
            StringMatcher::re_for_regex(Regex::new("(a|b)").unwrap()),
            "",
        );
        parse_and_check(r#"/\d/"#, StringMatcher::re_for_regex(Regex::new("\\d").unwrap()), "");
        parse_and_check(
            r#"/fizz\/buzz/"#,
            StringMatcher::re_for_regex(Regex::new("fizz/buzz").unwrap()),
            "",
        );

        expect_empty(r#"/unclosed"#);

        expect_err(r#"/(unclosed paren/"#);
    }

    #[test]
    fn any() {
        let empty_matcher = parse_and_check("| rest", StringMatcher::re_for_any(), "| rest");
        assert!(empty_matcher.matches("").unwrap());

        parse_and_check("| rest", StringMatcher::re_for_any(), "| rest");
        parse_and_check("*| rest", StringMatcher::re_for_any(), "| rest");
        parse_and_check("* | rest", StringMatcher::re_for_any(), "| rest");
        parse_and_check_with(
            StringVariant::AngleBracket,
            "> rest",
            StringMatcher::re_for_any(),
            "> rest",
        );
    }

    /// Test for fancy_regex specific feature (lookaround)
    #[test]
    fn fancy_regex_lookahead() {
        let re_instance = re(r#"foo(?=bar)"#); // Positive lookahead: matches "foo" only if followed by "bar"
        let matcher = StringMatcher {
            re: Ok(re_instance),
            replacement: None,
        };
        assert!(matcher.matches("foobar").unwrap());
        assert!(!matcher.matches("foo").unwrap());
        assert!(!matcher.matches("foobaz").unwrap());
    }

    #[test]
    fn replace_standalone_inline_with_empty_text() {
        let matcher = StringMatcher {
            re: Ok(re("abc")),
            replacement: Some(String::new()),
        };
        let node = MdElem::Inline(Inline::Text(Text {
            variant: TextVariant::Plain,
            value: "abc".to_string(),
        }));
        let replaced = matcher.match_replace_any(vec![node]).unwrap();
        assert!(replaced.matched_any);
        assert_eq!(
            replaced.item,
            vec![MdElem::Inline(Inline::Text(Text {
                variant: TextVariant::Plain,
                value: String::new(),
            }))]
        );
    }

    #[test]
    fn replace_standalone_inline_keeps_one_inline() {
        let matcher = StringMatcher {
            re: Ok(re("b")),
            replacement: Some("B".to_string()),
        };
        let node = MdElem::Inline(Inline::Text(Text {
            variant: TextVariant::Plain,
            value: "abc".to_string(),
        }));
        let replaced = matcher.match_replace_any(vec![node]).unwrap();
        assert!(replaced.matched_any);
        assert_eq!(
            replaced.item,
            vec![MdElem::Inline(Inline::Text(Text {
                variant: TextVariant::Plain,
                value: "aBc".to_string(),
            }))]
        );
    }

    fn parse_and_check_with(
        string_variant: StringVariant,
        text: &str,
        expect_re: Regex,
        expect_remaining: &str,
    ) -> StringMatcher {
        let (actual_matcher, actual_remaining) = match Matcher::parse(string_variant, text) {
            Ok(parsed) => parsed,
            Err(err) => {
                let public_err = ParseError::new(err);
                panic!("{public_err:?}")
            }
        };
        let expect = StringMatcher {
            re: Ok(expect_re),
            replacement: None,
        };
        let actual_string_matcher: StringMatcher = actual_matcher.into();
        assert_eq!(actual_string_matcher, expect);
        assert_eq!(actual_remaining, expect_remaining);
        expect
    }

    fn parse_and_check(text: &str, expect: Regex, expect_remaining: &str) -> StringMatcher {
        parse_and_check_with(StringVariant::Pipe, text, expect, expect_remaining)
    }

    fn expect_empty(text: &str) {
        parse_and_check(text, StringMatcher::re_for_any(), text);
    }

    fn expect_err(text: &str) {
        if let Ok(unexpected) = Matcher::parse(StringVariant::Pipe, text) {
            panic!("unexpected success: {unexpected:?}")
        }
    }

    fn re(value: &str) -> Regex {
        Regex::new(value).expect("test error")
    }

    fn re_insensitive(value: &str) -> Regex {
        let mut s = String::with_capacity(value.len() + 3);
        s.push_str("(?i)");
        s.push_str(value);
        re(&s)
    }

    impl From<&str> for StringMatcher {
        fn from(value: &str) -> Self {
            Self {
                re: Ok(Regex::from_str(value).unwrap()),
                replacement: None,
            }
        }
    }

    impl StringMatcher {
        pub(crate) fn matches(&self, haystack: &str) -> Result<bool, StringMatchError> {
            Ok(self.match_replace_string(haystack.to_string())?.matched_any)
        }
    }

    #[test]
    fn oversized_text_regex_size_limit_returns_err() {
        for case_sensitive in [true, false] {
            for anchor_start in [true, false] {
                for anchor_end in [true, false] {
                    let result = StringMatcher::re_from_text(
                        "a".repeat(4096),
                        case_sensitive,
                        anchor_start,
                        anchor_end,
                        Some(256),
                    );
                    let err = result.expect_err("expected size limit error instead of panic");
                    assert!(
                        err.to_string().contains("error building NFA"),
                        "unexpected error: {err}"
                    );
                }
            }
        }
    }

    #[test]
    fn text_matcher_compile_error_propagates_to_select_error() {
        let re = StringMatcher::re_from_text("a".repeat(4096), false, false, false, Some(256))
            .map_err(|err| StringMatchError::RegexError(Box::new(err)));
        assert!(re.is_err());

        let matcher = StringMatcher {
            re,
            replacement: Some("replacement".to_string()),
        };
        assert!(matcher.match_replace("a".to_string()).is_err());

        let err = matcher.match_replace_string("aaa".to_string()).unwrap_err();
        let select_err = err.to_select_error("paragraph");
        assert!(
            select_err.to_string().contains("paragraph selector"),
            "unexpected select error: {select_err}"
        );
        assert!(
            select_err.to_string().contains("error building NFA"),
            "unexpected select error: {select_err}"
        );

        let inline = Inline::Text(Text {
            variant: TextVariant::Plain,
            value: "aaa".to_string(),
        });
        assert!(matcher.match_replace_inlines(vec![inline.clone()]).is_err());
        assert!(matcher.match_replace_any(vec![MdElem::Inline(inline)]).is_err());
    }
}
