//! Backslash escapes for plain text, so that it's still the same text when the Markdown gets parsed again.
//!
//! This only escapes what would otherwise turn into markup. For example, the asterisk in `3 * 4` and the underscores in
//! `snake_case` never do, so they're left alone.

use crate::md_elem::elem::*;
use crate::output::fmt_md_inlines::{code_delimiter, span_delimiter};
use fancy_regex::Regex;
use std::cmp::max;
use std::collections::HashSet;
use std::ops::Range;
use std::sync::LazyLock;

/// Escapes each [`TextVariant::Plain`] in inlines that are on lines of their own, where something like `1. ` or `# `
/// would start a new block.
///
/// After a list item's `[x]`, the first line can't start a new block, but the others still can.
///
/// The results are in order, and don't include the texts within links, since those get written on their own (see
/// [`escape_link_text`]). If there's nothing to escape at all, they're empty. The other functions here work the same way.
pub(crate) fn escape_paragraph<'md>(
    inlines: impl IntoIterator<Item = &'md Inline> + Clone,
    first_line_can_start_block: bool,
) -> Vec<String> {
    let prefix = if first_line_can_start_block { "" } else { "[x] " };
    escape_texts(prefix, inlines, |line| {
        line.escape_inlines();
        line.escape_block_starts();
    })
}

/// Like [`escape_paragraph`], but for a heading's title.
pub(crate) fn escape_heading<'md>(inlines: impl IntoIterator<Item = &'md Inline> + Clone) -> Vec<String> {
    escape_texts("", inlines, |line| {
        line.escape_inlines();
        // ATX headings end at the first newline. A multiline one gets written as a paragraph with an underline.
        if line.markdown.contains('\n') {
            line.escape_block_starts();
        } else {
            line.escape_closing_hashes();
        }
    })
}

/// Like [`escape_paragraph`], but for where no block can start, like in a table cell.
pub(crate) fn escape_inlines<'md>(inlines: impl IntoIterator<Item = &'md Inline> + Clone) -> Vec<String> {
    escape_texts("", inlines, Line::escape_inlines)
}

/// Like [`escape_paragraph`], but for between the square brackets of a link.
pub(crate) fn escape_link_text<'md>(inlines: impl IntoIterator<Item = &'md Inline> + Clone) -> Vec<String> {
    escape_texts("[", inlines, |line| {
        line.push(LINK_END, Kind::Markup);
        line.escape_backslashes_and_brackets();
        line.escape_code_in_link();
        line.escape_spans();
    })
}

fn escape_texts<'md>(
    prefix: &str,
    inlines: impl IntoIterator<Item = &'md Inline> + Clone,
    escape: impl FnOnce(&mut Line),
) -> Vec<String> {
    if !may_need_escapes(inlines.clone()) {
        return Vec::new();
    }
    let mut line = Line::default();
    line.push(prefix, Kind::Markup);
    line.push_inlines(inlines);
    escape(&mut line);
    line.into_texts()
}

/// Whether any of the texts has a character that could need a backslash. Most don't, and then there's no need to look at
/// how they'll be written.
fn may_need_escapes<'md>(inlines: impl IntoIterator<Item = &'md Inline>) -> bool {
    inlines.into_iter().any(|inline| match inline {
        Inline::Text(Text {
            variant: TextVariant::Plain,
            value,
        }) => {
            let bytes = value.as_bytes();
            bytes.iter().enumerate().any(|(idx, byte)| match byte {
                // only for ordered lists
                b'.' | b')' => idx == 0 || bytes[idx - 1].is_ascii_digit(),
                _ => br"\`*_~<>&!]#+-=".contains(byte),
            })
        }
        Inline::Span(span) => may_need_escapes(&span.children),
        Inline::Text(_) | Inline::Link(_) | Inline::Image(_) | Inline::Footnote(_) => false,
    })
}

/// What comes after a link's text. The URL doesn't matter here.
const LINK_END: &str = "](_)";

/// The start of a block, if it's in the first line of a paragraph.
static BLOCK_START: LazyLock<Regex> = LazyLock::new(|| {
    block_start_regex(&[
        r"(?=[-+*](?:\s|$))",                     // unordered list
        r"[0-9]{1,9}(?=[.)](?:\s|$))",            // ordered list
        r"\[[ xX](?=\]\s)",                       // task, if this is in a list item
        r"\[\^[^\]]+(?=\]:)",                     // footnote definition
        r#"\[[^\]]+(?=\]:\s*\S+\s*(?:$|["'(]))"#, // link definition
    ])
});

/// Like [`BLOCK_START`], but for the other lines. Not every list can interrupt a paragraph.
static INTERRUPTING_BLOCK_START: LazyLock<Regex> = LazyLock::new(|| {
    block_start_regex(&[
        r"(?=[-+*]\s+\S)",
        r"1(?=[.)]\s+\S)",
        r"(?=-+$|=+$)", // the underline of a heading
    ])
});

/// Matches the start of a line up to where the backslash needs to go.
fn block_start_regex(alternatives: &[&str]) -> Regex {
    let in_any_line = [
        r">|```|~~~",                                  // block quote, code block
        r"#{1,6}(?:\s|$)",                             // heading
        r"(?:-\s*){3,}$|(?:\*\s*){3,}$|(?:_\s*){3,}$", // thematic break
        r"<[!?]",                                      // HTML comments, even if they never end
    ];
    regex(&format!(
        r"^\s*(?:(?={})|{})",
        in_any_line.join("|"),
        alternatives.join("|")
    ))
}

/// Something like `&lt;`, `&#60;` or `&#x3c;`.
static ENTITY: LazyLock<Regex> =
    LazyLock::new(|| regex(r"^&(?:[A-Za-z][A-Za-z0-9]{1,30}|#[0-9]{1,7}|#[xX][0-9A-Fa-f]{1,6});"));

/// Something like `<br>`, `</a>`, `<a href="#">`, `<!-- a -->`, `<https://example.com>` or `<me@example.com>`. For tags
/// with attributes, this doesn't check all of it, but it does rule out something like `List<String, Integer>`.
static TAG: LazyLock<Regex> =
    LazyLock::new(|| regex(r"^<(?:[!?]|/?[A-Za-z][A-Za-z0-9-]*(?:\s*/?>|\s+[A-Za-z_:])|[^\s<>:@]*[:@][^\s<>]*>)"));

fn regex(pattern: &str) -> Regex {
    Regex::new(pattern).expect("internal error")
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
enum Kind {
    /// Plain text; the only kind that we escape.
    Text,
    /// The delimiter that starts a [`Span`].
    SpanStart,
    /// The delimiter that ends a [`Span`].
    SpanEnd,
    /// Any other markup.
    Markup,
}

const SPAN_CHARS: [char; 3] = ['*', '_', '~'];

/// A sequence of one of the [`SPAN_CHARS`].
struct Delimiter {
    run: Range<usize>,
    opens: bool,
    closes: bool,
    /// The length modulo 3, and whether it could both open and close. See [`Self::has_counterpart`].
    class: (usize, bool),
}

impl Delimiter {
    /// Whether this can be paired up with any of the others. In the spec, that's rules 9 and 10 for emphasis: `2**10`
    /// can't close what `3*4` opens.
    fn has_counterpart(&self, others: &HashSet<(usize, bool)>) -> bool {
        let (len, is_both) = self.class;
        let mut others = others.iter();
        others.any(|(other_len, other_is_both)| {
            !(is_both || *other_is_both) || (len + other_len) % 3 != 0 || (len == 0 && *other_len == 0)
        })
    }
}

/// Whether a delimiter can open a span (if `inside` is what comes after it, and `outside` what's before it) or close one
/// (the other way around). These are the spec's rules for left- and right-flanking delimiters.
fn can_delimit(delimiter: char, inside: char, outside: char) -> bool {
    let is_blocked = outside.is_alphanumeric() && (delimiter == '_' || is_punctuation(inside));
    !is_blocked && !inside.is_whitespace()
}

/// The inlines as they'll be written, but without the escapes.
#[derive(Default)]
struct Line {
    markdown: String,
    /// For each byte, what it's part of.
    kinds: Vec<Kind>,
    /// For each byte, whether it needs a backslash before it.
    escapes: Vec<bool>,
    /// Where the plain texts are.
    texts: Vec<Range<usize>>,
}

impl Line {
    fn push_inlines<'md>(&mut self, inlines: impl IntoIterator<Item = &'md Inline>) {
        for inline in inlines {
            match inline {
                Inline::Text(Text { variant, value }) => match variant {
                    TextVariant::Plain => {
                        let start = self.markdown.len();
                        self.push(value, Kind::Text);
                        self.texts.push(start..self.markdown.len());
                    }
                    TextVariant::Code => {
                        let delimiter = code_delimiter(value);
                        self.push(&format!("{delimiter}{value}{delimiter}"), Kind::Markup);
                    }
                    TextVariant::Math => self.push(&format!("${value}$"), Kind::Markup),
                    TextVariant::InlineHtml => self.push(value, Kind::Markup),
                },
                Inline::Span(Span { variant, children }) => {
                    self.push(span_delimiter(*variant), Kind::SpanStart);
                    self.push_inlines(children);
                    self.push(span_delimiter(*variant), Kind::SpanEnd);
                }
                Inline::Link(Link::Standard(link)) => {
                    // The link's text gets escaped on its own, so from here, it's all just markup.
                    let mut display = Self::default();
                    display.push_inlines(&link.display);
                    display.escape_code_in_link();
                    self.push("[", Kind::Markup);
                    self.push(&display.escaped(0..display.markdown.len()), Kind::Markup);
                    self.push(LINK_END, Kind::Markup);
                }
                Inline::Link(Link::Autolink(link)) => match link.style {
                    AutolinkStyle::Bracketed => self.push(&format!("<{}>", link.url), Kind::Markup),
                    AutolinkStyle::Bare => self.push(&link.url, Kind::Markup),
                },
                Inline::Image(image) => self.push(&format!("![{}{LINK_END}", image.alt), Kind::Markup),
                Inline::Footnote(_) => self.push("[^1]", Kind::Markup),
            }
        }
    }

    fn push(&mut self, markdown: &str, kind: Kind) {
        self.markdown.push_str(markdown);
        self.kinds.resize(self.markdown.len(), kind);
        self.escapes.resize(self.markdown.len(), false);
    }

    fn into_texts(self) -> Vec<String> {
        self.texts.iter().map(|range| self.escaped(range.clone())).collect()
    }

    fn escaped(&self, range: Range<usize>) -> String {
        let mut result = String::with_capacity(range.len());
        for (idx, ch) in self.markdown[range.clone()].char_indices() {
            if self.escapes[range.start + idx] {
                result.push('\\');
            }
            result.push(ch);
        }
        result
    }

    /// Escapes whichever bytes in the range are plain text.
    fn escape(&mut self, range: Range<usize>) {
        for idx in range {
            self.escapes[idx] |= self.kinds[idx] == Kind::Text;
        }
    }

    /// Escapes a character wherever it's plain text and matches the predicate, which gets its index.
    fn escape_each(&mut self, ch: char, is_special: impl Fn(&Self, usize) -> bool) {
        let indices = self.markdown.match_indices(ch).map(|(idx, _)| idx);
        let special: Vec<_> = indices.filter(|idx| is_special(self, *idx)).collect();
        special.into_iter().for_each(|idx| self.escape(idx..idx + 1));
    }

    /// Escapes everything that's special no matter where the line is.
    fn escape_inlines(&mut self) {
        self.escape_backslashes_and_brackets();
        self.escape_code();
        self.escape_spans();
    }

    fn escape_backslashes_and_brackets(&mut self) {
        self.escape_each('\\', |me, idx| {
            me.markdown[idx + 1..].starts_with(|next: char| next.is_ascii_punctuation() || next == '\n')
        });
        self.escape_each('&', |me, idx| ENTITY.is_match(&me.markdown[idx..]).unwrap_or(true));

        // HTML tags and autolinks
        let is_closing = |idx: &usize| self.kinds[*idx] == Kind::Text && self.markdown.as_bytes()[*idx] == b'>';
        let last_closing = (0..self.kinds.len()).rev().find(is_closing);
        self.escape_each('<', |me, idx| {
            Some(idx) < last_closing && TAG.is_match(&me.markdown[idx..]).unwrap_or(true)
        });

        // An exclamation mark before a link would turn it into an image.
        self.escape_each('!', |me, idx| {
            me.markdown[idx + 1..].starts_with('[') && me.kinds[idx + 1] == Kind::Markup
        });

        // Links, like `[text](url)` or `[text](url "title")`. But in `[text](some more text)`, there can't be a URL.
        let mut openings = self.markdown.match_indices('[').map(|(idx, _)| idx);
        let Some(first_opening) = openings.find(|idx| self.kinds[*idx] == Kind::Text) else {
            return;
        };
        let mut endings = Vec::new();
        let mut word_start = 0;
        for word in self.markdown.split_inclusive(char::is_whitespace) {
            let word_end = word_start + word.len();
            let last_parenthesis = word.rfind(')');
            for (idx, _) in word.match_indices("](") {
                let is_url = last_parenthesis > Some(idx)
                    || word[idx..].trim_end().len() == 2
                    || ends_link(&self.markdown[word_end..])
                    || self.is_bracketed_url(word_start + idx + 2);
                if is_url && word_start + idx > first_opening {
                    endings.push(word_start + idx);
                }
            }
            word_start = word_end;
        }
        endings.into_iter().for_each(|idx| self.escape(idx..idx + 1));
    }

    /// Whether there's something like `<a b>)` at the index, which is a URL even though it has a space.
    fn is_bracketed_url(&self, idx: usize) -> bool {
        let Some(url) = self.markdown[idx..].strip_prefix('<') else {
            return false;
        };
        let end = url.find(['<', '>', '\n']);
        !self.escapes[idx] && end.is_some_and(|end| url[end..].strip_prefix('>').is_some_and(ends_link))
    }

    /// Finds the sequences of a character, like `**`.
    fn runs(&self, ch: char) -> Vec<Range<usize>> {
        let mut result: Vec<Range<usize>> = Vec::new();
        for (idx, _) in self.markdown.match_indices(ch) {
            match result.last_mut() {
                Some(run) if run.end == idx => run.end += 1,
                _ => result.push(idx..idx + 1),
            }
        }
        result
    }

    fn contains(&self, range: &Range<usize>, kind: Kind) -> bool {
        self.kinds[range.clone()].contains(&kind)
    }

    /// Escapes backticks that would start or end inline code.
    ///
    /// That takes two runs of the same length. The second one can be escaped: backslashes don't mean anything within
    /// inline code. So if there's any such pair, we need to escape all of the backticks.
    fn escape_code(&mut self) {
        let runs = self.runs('`');
        let mut lengths_after = HashSet::new();
        let has_code = runs.iter().rev().any(|run| {
            let has_counterpart = !lengths_after.insert(run.len());
            let touches_code = self.contains(run, Kind::Markup);
            self.contains(run, Kind::Text) && (has_counterpart || touches_code)
        });
        if has_code {
            runs.into_iter().for_each(|run| self.escape(run));
        }
    }

    /// Like [`Self::escape_code`], but the counterpart could also be after the link, where we can't see it.
    fn escape_code_in_link(&mut self) {
        self.runs('`').into_iter().for_each(|run| self.escape(run));
    }

    /// Escapes asterisks, underscores and tildes that would start or end a [`Span`].
    ///
    /// Each of those needs a counterpart, which can be other text or the delimiter of the span that the text is in.
    fn escape_spans(&mut self) {
        for ch in SPAN_CHARS {
            let mut delimiters = Vec::new();
            for run in self.runs(ch) {
                if self.kinds[run.clone()].iter().all(|kind| *kind == Kind::Markup) {
                    continue;
                }
                let is_start = self.contains(&run, Kind::SpanStart);
                let is_end = self.contains(&run, Kind::SpanEnd);
                if is_start || is_end {
                    self.escape(run.clone()); // if there's also text, it's right next to the span's delimiter
                }
                let before = self.markdown[..run.start].chars().next_back().unwrap_or(' ');
                let after = self.markdown[run.end..].chars().next().unwrap_or(' ');
                let opens = can_delimit(ch, after, before);
                let closes = can_delimit(ch, before, after);
                // Parsers don't agree on whether other delimiters count as punctuation.
                let is_unclear = |inside: char| ch != '_' && SPAN_CHARS.contains(&inside);
                delimiters.push(Delimiter {
                    // A span's delimiters are each other's counterpart. But the first one could also close something.
                    opens: (opens || is_unclear(after)) && !is_start && !is_end,
                    closes: (closes || is_unclear(before)) && !is_end,
                    class: (run.len() % 3, opens && closes),
                    run,
                });
            }

            let mut openers = HashSet::new();
            let mut open_spans = 0;
            for delimiter in &delimiters {
                let is_in_span = open_spans > 0 && (delimiter.opens || delimiter.closes);
                if is_in_span || (delimiter.closes && delimiter.has_counterpart(&openers)) {
                    self.escape(delimiter.run.clone());
                }
                if delimiter.opens {
                    openers.insert(delimiter.class);
                }
                for kind in &self.kinds[delimiter.run.clone()] {
                    match kind {
                        Kind::SpanStart => open_spans += 1,
                        Kind::SpanEnd => open_spans -= 1,
                        Kind::Text | Kind::Markup => {}
                    }
                }
            }
            let mut closers = HashSet::new();
            for delimiter in delimiters.iter().rev() {
                if delimiter.opens && delimiter.has_counterpart(&closers) {
                    self.escape(delimiter.run.clone());
                }
                if delimiter.closes {
                    closers.insert(delimiter.class);
                }
            }
        }
    }

    /// Escapes the last `#`s in something like `# Heading #`, which wouldn't be part of the title.
    fn escape_closing_hashes(&mut self) {
        let title = self.markdown.trim_end();
        let without_hashes = title.trim_end_matches('#');
        if without_hashes.len() < title.len() && !without_hashes.ends_with(|ch: char| !ch.is_whitespace()) {
            self.escape(without_hashes.len()..without_hashes.len() + 1);
        }
    }

    fn escape_block_starts(&mut self) {
        let mut block_starts = Vec::new();
        let mut line_start = 0;
        for line in self.markdown.split_inclusive('\n') {
            let regex = if line_start == 0 {
                &BLOCK_START
            } else {
                &INTERRUPTING_BLOCK_START
            };
            if let Ok(Some(found)) = regex.find(line.trim_end()) {
                let rest = &line[found.end()..];
                // Escaping just the first char of a code fence could still leave a delimiter for inline code.
                let fence_len = rest.len() - rest.trim_start_matches(['`', '~']).len();
                let start = line_start + found.end();
                block_starts.push(start..start + max(fence_len, 1));
            }
            line_start += line.len();
        }
        block_starts.into_iter().for_each(|range| self.escape(range));
    }
}

/// Whether a link could end here, if its URL is right before this: with a parenthesis, or with a title first.
fn ends_link(after_url: &str) -> bool {
    after_url.trim_start().starts_with(['"', '\'', '(', ')'])
}

/// Whether it's ASCII punctuation or one of the most common other kinds. The rest doesn't matter much: if we don't
/// recognize it, we may escape something that didn't need it.
fn is_punctuation(ch: char) -> bool {
    let is_in_block = matches!(ch, '\u{2010}'..='\u{205E}' | '\u{3001}'..='\u{301F}' | '\u{FF01}'..='\u{FF65}');
    ch.is_ascii_punctuation() || (is_in_block && !ch.is_alphanumeric())
}

#[cfg(test)]
mod tests {
    use crate::md_elem::elem::*;
    use crate::md_elem::{MdContext, MdDoc, MdElem, ParseOptions};
    use crate::output::{InlineElemOptions, LinkTransform, MdWriter, MdWriterOptions};

    #[test]
    fn needed_escapes() {
        for md in [
            r"\*not emphasis\*, \_not emphasis\_, \*\*not strong\*\*, \~\~not deleted\~\~",
            r"\*not emphasis, **strong** or `code`\*",
            r"**\*strong**, _\_emphasis_ and ~~\~deleted~~",
            r"**strong\*, still strong**",
            r"\***init**\* and _foo_\_bar_",
            r"\`not code\` and \`\`not code\`\`",
            r"\`not code, `code`",
            r"\<name>, \</name>, \<a href='#'>, \<!-- comment -->",
            r"\<https://example.com> and \<me@example.com>",
            r"\&lt;, \&#60; and \&#x3c;",
            r"[not a link\](https://example.com) or [this\](</> 'title')",
            r"[not a link\](<1 2>) or [this\](<1 2> 'title')",
            r"\![not an image](https://example.com)",
            r"[a link with \*text\*, \`text\` and \<text>](https://example.com)",
            r"\\_emphasis_, \\\*not emphasis\* and \\\",
        ] {
            check(md, md);
        }
    }

    #[test]
    fn needed_escapes_at_line_starts() {
        for text in [
            r"1986\. A great year",
            r"1\) one",
            r"\# hash",
            r"\#",
            r"\> quote",
            r"\- item",
            r"\+ item",
            r"\* item",
            r"\-",
            r"\---",
            r"\* * *",
            r"\`\`\`",
            r"\~\~\~",
            r"[ \] task",
            r"[link\]: https://example.com",
            r"[link\]: https://example.com 'title'",
            r"[^footnote\]: some text",
            "text\n\\# hash",
            "text\n\\> quote",
            "text\n\\- item",
            "text\n1\\. item",
            "text\n\\---",
            "text\n\\===",
        ] {
            check(text, text);
            let in_item = format!("- {}", text.replace('\n', "\n  "));
            check(&in_item, &in_item);
            let in_quote = format!("> {}", text.replace('\n', "\n> "));
            check(&in_quote, &in_quote);
        }
    }

    #[test]
    fn needed_escapes_in_headings() {
        check(r"# Heading \#", r"# Heading \#");
        check(r"# Heading \##", r"# Heading \##");
        check("1\\. two\nlines\n===", "1\\. two\nlines\n===");
    }

    #[test]
    fn entities_become_escapes() {
        check("&lt;name&gt; &amp;amp; &#42;text&#42;", r"\<name> \&amp; \*text\*");
    }

    #[test]
    fn no_unneeded_escapes() {
        for md in [
            "3 * 4 * 5, 3*4 and 2**10",
            "snake_case_name, _private and $some_VAR_",
            "Price*, ** and *.md or *.rs",
            "about ~5 to ~10",
            "it`s one backtick",
            "a < b && b > c, <3, x <= y >= z, List<String, Integer> and <stdio.h>",
            "R&D, AT&T; and a && b;",
            "array[0][1], [text], [text] (more text) and [text](more text)",
            "[text](<1 2> more text)",
            r"C:\Users\me, \d+ and \",
            "Wow! [link](https://example.com)",
            "[Fix]: this isn't a link",
            "1986 was\n1986. A great year",
            "text - more text # 1. text > text",
            "-5, +5, #5, 5.5 and 1.",
            "text\n+",
            "#hashtag",
            "https://example.com/a_b_c/*?d=_e_&f=~g~",
            "# 1. Introduction",
            "# - C#",
            "- [x] 1. done",
            "**类型。**即便 and **bold: ** text",
        ] {
            check(md, md);
        }
    }

    #[test]
    fn next_to_math() {
        let mut options = ParseOptions::gfm();
        options.mdast_options.constructs.math_text = true;
        let md = r"\\$x$";
        assert_eq!(write(&MdDoc::parse(md, &options).unwrap()), md);
    }

    #[test]
    fn next_to_url_with_asterisk() {
        let url = Inline::Link(Link::Autolink(Autolink {
            url: "https://example.com/*".to_string(),
            style: AutolinkStyle::Bare,
        }));
        let text = Inline::Text(Text {
            variant: TextVariant::Plain,
            value: "*text*".to_string(),
        });
        let body = vec![url, text];
        let doc = MdDoc {
            roots: vec![MdElem::Paragraph(Paragraph { body })],
            ctx: MdContext::empty(),
        };
        assert_eq!(write(&doc), r"https://example.com/*\*text\*");
    }

    /// Everything that's special, next to everything else that's special.
    #[test]
    fn combinations() {
        let parts = [
            "a", "*", "**", "_", "__", "~~", "`", "``", "[", "]", "](", "](b)", "!", "&", "&lt;", "<", "<b>", ">",
            "\\", "#", "-", "---", "+", "=", "1.", "2)", "|", ":", "/",
        ];
        for first in parts {
            for second in parts {
                for between in ["", " ", "\n"] {
                    let text = format!("{first}{between}{second}a{first}");
                    let escape = |ch: char| {
                        if ch.is_ascii_punctuation() {
                            vec!['\\', ch]
                        } else {
                            vec![ch]
                        }
                    };
                    let md: String = text.chars().flat_map(escape).collect();
                    check_round_trip(&md);
                }
            }
        }
    }

    fn check(md: &str, expected: &str) {
        assert_eq!(check_round_trip(md), expected);
    }

    /// Writes the Markdown, and checks that parsing the result gives the same elements.
    fn check_round_trip(md: &str) -> String {
        let parse = |md: &str| MdDoc::parse(md, &ParseOptions::gfm()).unwrap();
        let doc = parse(md);
        let written = write(&doc);
        assert_eq!(parse(&written).roots, doc.roots, "for {md:?}, written as {written:?}");
        written
    }

    fn write(doc: &MdDoc) -> String {
        let options = MdWriterOptions {
            inline_options: InlineElemOptions {
                link_format: LinkTransform::Keep,
                renumber_footnotes: false,
            },
            ..MdWriterOptions::default()
        };
        let mut written = String::new();
        MdWriter::with_options(options).write(&doc.ctx, &doc.roots, &mut written);
        written.trim_end_matches('\n').to_string()
    }
}
