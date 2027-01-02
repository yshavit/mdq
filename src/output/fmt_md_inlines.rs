use crate::md_elem::elem::*;
use crate::md_elem::*;
use crate::output::escape::{escape_heading, escape_inlines, escape_link_text, escape_paragraph};
use crate::output::footnote_transform::FootnoteTransformer;
use crate::output::link_transform::{LinkLabel, LinkTransform, LinkTransformer};
use crate::util::output::{Output, SimpleWrite};
use derive_builder::Builder;
use serde::Serialize;
use std::borrow::Cow;
use std::cmp::max;
use std::collections::{HashMap, HashSet};

/// Options for formatting inline elements.
#[derive(Copy, Clone, Default, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Builder)]
pub struct InlineElemOptions {
    pub link_format: LinkTransform,
    pub renumber_footnotes: bool,
}

pub(crate) struct MdInlinesWriter<'md> {
    ctx: &'md MdContext,
    seen_links: HashSet<LinkLabel<'md>>,
    seen_footnotes: HashSet<&'md str>,
    pending_references: PendingReferences<'md>,
    link_transformer: LinkTransformer,
    footnote_transformer: FootnoteTransformer<'md>,
}

struct PendingReferences<'md> {
    links: HashMap<LinkLabel<'md>, UrlAndTitle<'md>>,
    footnotes: HashSet<&'md FootnoteId>,
}

impl PendingReferences<'_> {
    fn with_capacity(capacity: usize) -> Self {
        Self {
            links: HashMap::with_capacity(capacity),
            footnotes: HashSet::with_capacity(capacity),
        }
    }
}

#[derive(Serialize, Debug, PartialEq, Eq, Copy, Clone, Hash)]
pub(crate) struct UrlAndTitle<'md> {
    pub(crate) url: &'md String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) title: &'md Option<String>,
}

#[derive(Debug, Copy, Clone)]
pub(crate) enum LinkLikeType {
    Link,
    Image,
}

pub(crate) trait LinkLike<'md> {
    fn link_info(&self) -> (LinkLikeType, LinkLabel<'md>, &'md LinkDefinition);
}

impl<'md> LinkLike<'md> for &'md StandardLink {
    fn link_info(&self) -> (LinkLikeType, LinkLabel<'md>, &'md LinkDefinition) {
        (LinkLikeType::Link, LinkLabel::Inline(&self.display), &self.link)
    }
}

impl<'md> LinkLike<'md> for &'md Image {
    fn link_info(&self) -> (LinkLikeType, LinkLabel<'md>, &'md LinkDefinition) {
        (
            LinkLikeType::Image,
            LinkLabel::Text(Cow::Borrowed(&self.alt)),
            &self.link,
        )
    }
}

/// Runs the function with an output that doesn't wrap text, and returns what it wrote.
pub(crate) fn write_to_string(write: impl FnOnce(&mut Output<String>)) -> String {
    let mut out = Output::without_text_wrapping(String::with_capacity(32)); // rough guess
    write(&mut out);
    out.take_underlying().unwrap()
}

impl<'md> MdInlinesWriter<'md> {
    pub(crate) fn new(ctx: &'md MdContext, options: InlineElemOptions, nodes: &'md [MdElem]) -> Self {
        let pending_refs_capacity = 8; // arbitrary guess
        Self {
            ctx,
            seen_links: HashSet::with_capacity(pending_refs_capacity),
            seen_footnotes: HashSet::with_capacity(pending_refs_capacity),
            pending_references: PendingReferences::with_capacity(pending_refs_capacity),
            link_transformer: LinkTransformer::new(options.link_format, nodes, ctx),
            footnote_transformer: FootnoteTransformer::new(options.renumber_footnotes),
        }
    }

    pub(crate) fn has_pending_links(&self) -> bool {
        !self.pending_references.links.is_empty()
    }

    pub(crate) fn has_pending_footnotes(&self) -> bool {
        !self.pending_references.footnotes.is_empty()
    }

    pub(crate) fn count_pending_links(&self) -> usize {
        self.pending_references.links.len()
    }

    pub(crate) fn count_pending_footnotes(&self) -> usize {
        self.pending_references.footnotes.len()
    }

    pub(crate) fn drain_pending_links(&mut self) -> Vec<(LinkLabel<'md>, UrlAndTitle<'md>)> {
        self.pending_references.links.drain().collect()
    }

    pub(crate) fn drain_pending_footnotes(&mut self) -> Vec<(String, &'md Vec<MdElem>)> {
        let mut result = Vec::with_capacity(self.pending_references.footnotes.len());
        let mut to_stringer = self.footnote_transformer.new_to_stringer();

        for fid in self.pending_references.footnotes.drain() {
            let transformed_k = to_stringer.transform(fid.as_str());
            let ctx = self.ctx;
            let footnote_value = ctx.get_footnote(fid);
            result.push((transformed_k, footnote_value))
        }
        result
    }

    /// Writes inlines that are on lines of their own. See [`escape_paragraph`] for the `first_line_can_start_block`.
    pub(crate) fn write_paragraph<I, W>(&mut self, out: &mut Output<W>, elems: I, first_line_can_start_block: bool)
    where
        I: IntoIterator<Item = &'md Inline> + Clone,
        W: SimpleWrite,
    {
        let escaped_texts = escape_paragraph(elems.clone(), first_line_can_start_block);
        self.write_escaped(out, elems, escaped_texts);
    }

    /// Writes a heading's title, without the `#`s or the underline.
    pub(crate) fn write_heading<I, W>(&mut self, out: &mut Output<W>, elems: I)
    where
        I: IntoIterator<Item = &'md Inline> + Clone,
        W: SimpleWrite,
    {
        let escaped_texts = escape_heading(elems.clone());
        self.write_escaped(out, elems, escaped_texts);
    }

    /// Writes inlines where no block can start, like in a table cell.
    pub(crate) fn write_inlines<I, W>(&mut self, out: &mut Output<W>, elems: I)
    where
        I: IntoIterator<Item = &'md Inline> + Clone,
        W: SimpleWrite,
    {
        let escaped_texts = escape_inlines(elems.clone());
        self.write_escaped(out, elems, escaped_texts);
    }

    /// Writes what's between the square brackets of a link.
    pub(crate) fn write_link_text<I, W>(&mut self, out: &mut Output<W>, elems: I)
    where
        I: IntoIterator<Item = &'md Inline> + Clone,
        W: SimpleWrite,
    {
        let escaped_texts = escape_link_text(elems.clone());
        self.write_escaped(out, elems, escaped_texts);
    }

    fn write_escaped<I, W>(&mut self, out: &mut Output<W>, elems: I, escaped_texts: Vec<String>)
    where
        I: IntoIterator<Item = &'md Inline>,
        W: SimpleWrite,
    {
        let mut escaped_texts = escaped_texts.into_iter();
        for elem in elems {
            self.write_inline_element(out, elem, &mut escaped_texts);
        }
    }

    /// Writes a single element. The `escaped_texts` are for each [`TextVariant::Plain`] in it, as per [`escape_paragraph`].
    fn write_inline_element<W>(
        &mut self,
        out: &mut Output<W>,
        elem: &'md Inline,
        escaped_texts: &mut impl Iterator<Item = String>,
    ) where
        W: SimpleWrite,
    {
        match elem {
            Inline::Span(Span { variant, children }) => {
                let surround = span_delimiter(*variant);
                out.write_str(surround);
                for child in children {
                    self.write_inline_element(out, child, escaped_texts);
                }
                out.write_str(surround);
            }
            Inline::Text(Text {
                variant: TextVariant::Plain,
                value,
            }) => {
                let escaped = escaped_texts.next();
                out.write_str(escaped.as_ref().unwrap_or(value));
            }
            Inline::Text(Text { variant, value }) => {
                let (surround_ch, surround_space) = match variant {
                    TextVariant::Plain | TextVariant::InlineHtml => (Cow::Borrowed(""), false),
                    TextVariant::Math => (Cow::Borrowed("$"), false),
                    TextVariant::Code => (code_delimiter(value), BackticksInfo::from(value.as_str()).at_either_end),
                };
                out.write_str(&surround_ch);
                if surround_space {
                    out.write_char(' ');
                }
                out.write_str(value);
                if surround_space {
                    out.write_char(' ');
                }
                out.write_str(&surround_ch);
            }
            Inline::Link(link) => match link {
                Link::Standard(standard_link) => self.write_linklike(out, standard_link),
                Link::Autolink(autolink) => match autolink.style {
                    AutolinkStyle::Bracketed => {
                        out.write_char('<');
                        out.write_str(&autolink.url);
                        out.write_char('>');
                    }
                    AutolinkStyle::Bare => {
                        out.write_str(&autolink.url);
                    }
                },
            },
            Inline::Image(image) => self.write_linklike(out, image),
            Inline::Footnote(footnote_id) => {
                out.write_str("[^");
                self.footnote_transformer.write(out, footnote_id.as_str());
                out.write_char(']');
                self.add_footnote(elem);
            }
        }
    }

    /// Adds all of the elements' inlines to `out`, in document order.
    fn find_inlines(elems: &'md [MdElem], out: &mut Vec<&'md Inline>) {
        for elem in elems {
            match elem {
                MdElem::Doc(doc) => {
                    Self::find_inlines(doc, out);
                }
                MdElem::BlockQuote(block) => {
                    Self::find_inlines(&block.body, out);
                }
                MdElem::List(list) => {
                    for li in &list.items {
                        Self::find_inlines(&li.item, out);
                    }
                }
                MdElem::Section(section) => {
                    out.extend(&section.title);
                    Self::find_inlines(&section.body, out);
                }
                MdElem::Paragraph(para) => {
                    out.extend(&para.body);
                }
                MdElem::Table(table) => {
                    for row in &table.rows {
                        for cell in row {
                            out.extend(cell);
                        }
                    }
                }
                MdElem::Inline(inline) => {
                    out.push(inline);
                }
                MdElem::CodeBlock(_) | MdElem::FrontMatter(_) | MdElem::BlockHtml(_) | MdElem::ThematicBreak => {
                    // nothing
                }
            }
        }
    }

    /// Adds a footnote, and searches its text to find any link references and additional footnotes.
    /// Otherwise, by the time we see them it'll be too late to add them to their respective
    /// collections.
    fn add_footnote(&mut self, footnote: &'md Inline) {
        // Use a heap-allocated stack instead of recursion, so that long footnote chains can't overflow the call stack.
        let mut unvisited = vec![footnote];
        while let Some(inline) = unvisited.pop() {
            match inline {
                Inline::Footnote(label) => {
                    if self.seen_footnotes.insert(label.as_str()) {
                        self.pending_references.footnotes.insert(label);
                        let start = unvisited.len();
                        Self::find_inlines(self.ctx.get_footnote(label), &mut unvisited);
                        // Reversed, so that they get popped in document order: the first link reference wins.
                        unvisited[start..].reverse();
                    }
                }
                Inline::Span(item) => {
                    unvisited.extend(item.children.iter().rev());
                }
                Inline::Link(Link::Standard(link)) => {
                    let link_label = match &link.link.reference {
                        LinkReference::Inline => None,
                        LinkReference::Full(reference) => Some(LinkLabel::Text(Cow::Borrowed(reference))),
                        LinkReference::Collapsed | LinkReference::Shortcut => Some(LinkLabel::Inline(&link.display)),
                    };
                    if let Some(label) = link_label {
                        self.add_link_reference(label, &link.link);
                    }
                }
                Inline::Image(_) | Inline::Text(_) | Inline::Link(Link::Autolink(_)) => {
                    // nothing
                }
            }
        }
    }

    /// Writes the inline portion of the link, which may be the full link if it was originally inlined.
    ///
    /// Examples:
    ///
    /// ```md
    /// [an inline link](https://example.com)
    /// [a referenced link][1]
    /// ```
    ///
    /// The `contents` function is what writes e.g. `an inline link` above. It's a function because it may be a recursive
    /// call into [`Self::write_link_text`] (for links) or just simple text (for image alts).
    pub(crate) fn write_linklike<W, L>(&mut self, out: &mut Output<W>, link_like: L)
    where
        W: SimpleWrite,
        L: LinkLike<'md> + Copy,
    {
        out.without_wrapping(|out| {
            let (link_type, label, link) = link_like.link_info();
            if matches!(link_type, LinkLikeType::Image) {
                out.write_char('!');
            }
            out.write_char('[');

            match &label {
                LinkLabel::Text(text) => self.write_link_descriptions(out, text),
                LinkLabel::Inline(text) => {
                    // Write to a string, and then dump that to out. This lets us escaping, and will
                    // eventually let us handle matched square brackets.
                    // Note that it's not really worth it to do the transformation "on the fly":
                    // the SimpleWrite trait only writes strings anyway (not chars), so even if we
                    // had an intercepting transform, it would still have to work on allocated strings.
                    // So we may as well just do it once.
                    // This could be output a bit nicer: see #183.
                    let mut sub_out = Output::without_text_wrapping(String::with_capacity(64));
                    self.write_link_text(&mut sub_out, *text);
                    let as_string = sub_out.take_underlying().unwrap();
                    self.write_link_descriptions(out, &as_string);
                }
            }

            out.write_char(']');

            let link_ref = self.link_transformer.apply(&link.reference);
            let reference_to_add = match link_ref {
                LinkReference::Inline => {
                    out.write_char('(');
                    // `[text]()` is fine as is, but with a title, the empty URL needs to be there, as `<>`.
                    if !link.url.is_empty() || link.title.is_some() {
                        self.write_url(out, &link.url);
                    }
                    self.write_url_title(out, &link.title);
                    out.write_char(')');
                    None
                }
                LinkReference::Full(identifier) => {
                    out.write_char('[');
                    out.write_str(&identifier);
                    out.write_char(']');
                    Some(LinkLabel::Text(Cow::from(identifier)))
                }
                LinkReference::Collapsed => {
                    out.write_str("[]");
                    Some(label)
                }
                LinkReference::Shortcut => Some(label),
            };

            if let Some(reference_label) = reference_to_add {
                self.add_link_reference(reference_label, link);
            }
        });
    }

    fn add_link_reference(&mut self, reference_label: LinkLabel<'md>, link: &'md LinkDefinition) {
        if self.seen_links.insert(reference_label.clone()) {
            self.pending_references.links.insert(
                reference_label,
                UrlAndTitle {
                    url: &link.url,
                    title: &link.title,
                },
            );
            // else warn?
        }
    }

    fn write_link_descriptions<W>(&mut self, out: &mut Output<W>, description: &str)
    where
        W: SimpleWrite,
    {
        let mut unbalanced_opening_brackets = Vec::new();
        let mut unbalanced_closing_brackets = Vec::new();

        // Detect unbalanced square brackets, store positions. Ones that are already escaped don't count.
        let mut is_escaped = false;
        description.chars().enumerate().for_each(|(index, ch)| {
            let was_escaped = is_escaped;
            is_escaped = ch == '\\' && !was_escaped;
            match ch {
                _ if was_escaped => {}
                '[' => {
                    unbalanced_opening_brackets.push(index);
                }
                ']' if unbalanced_opening_brackets.pop().is_none() => {
                    unbalanced_closing_brackets.push(index);
                }
                ']' => {}
                _ => (),
            };
        });

        // Escape unbalanced square brackets.
        let mut next_open = unbalanced_opening_brackets.into_iter().peekable();
        let mut next_close = unbalanced_closing_brackets.into_iter().peekable();
        for (index, ch) in description.chars().enumerate() {
            match ch {
                '[' if next_open.peek() == Some(&index) => {
                    next_open.next();
                    out.write_str("\\[");
                }
                ']' if next_close.peek() == Some(&index) => {
                    next_close.next();
                    out.write_str("\\]");
                }
                _ => out.write_char(ch),
            }
        }
    }

    /// Writes a link's URL, in angle brackets if it needs them (for example, if it contains spaces).
    pub(crate) fn write_url<W>(&mut self, out: &mut Output<W>, url: &str)
    where
        W: SimpleWrite,
    {
        if !needs_angle_brackets(url) {
            out.write_str(url);
            return;
        }
        out.write_char('<');
        for ch in url.chars() {
            if matches!(ch, '<' | '>' | '\\') {
                out.write_char('\\');
            }
            out.write_char(ch);
        }
        out.write_char('>');
    }

    pub(crate) fn write_url_title<W>(&mut self, out: &mut Output<W>, title: &Option<String>)
    where
        W: SimpleWrite,
    {
        let Some(title) = title else { return };
        out.write_char(' ');
        TitleQuote::find_best_strategy(title).escape_to(title, out);
    }
}

pub(crate) fn span_delimiter(variant: SpanVariant) -> &'static str {
    match variant {
        SpanVariant::Delete => "~~",
        SpanVariant::Emphasis => "_",
        SpanVariant::Strong => "**",
    }
}

pub(crate) fn code_delimiter(code: &str) -> Cow<'static, str> {
    match BackticksInfo::from(code).count {
        0 => Cow::Borrowed("`"),
        count => Cow::Owned("`".repeat(count + 1)),
    }
}

struct BackticksInfo {
    count: usize,
    at_either_end: bool,
}

impl From<&str> for BackticksInfo {
    fn from(s: &str) -> Self {
        let mut overall_max = 0;
        let mut current_stretch = 0;
        for c in s.chars() {
            match c {
                '`' => current_stretch += 1,
                _ => {
                    if current_stretch > 0 {
                        overall_max = max(current_stretch, overall_max);
                        current_stretch = 0;
                    }
                }
            }
        }
        let count = max(current_stretch, overall_max);
        let at_either_end = s.starts_with('`') || s.ends_with('`');
        Self { count, at_either_end }
    }
}

enum TitleQuote {
    Double,
    Single,
    Paren,
}

impl TitleQuote {
    pub(crate) fn find_best_strategy(text: &str) -> Self {
        [Self::Double, Self::Single, Self::Paren]
            .into_iter()
            .find(|strategy| !strategy.has_conflicts(text))
            .unwrap_or(TitleQuote::Double)
    }

    fn get_surround_chars(&self) -> (char, char) {
        match self {
            TitleQuote::Double => ('"', '"'),
            TitleQuote::Single => ('\'', '\''),
            TitleQuote::Paren => ('(', ')'),
        }
    }

    fn get_conflict_char_fn(surrounds: (char, char)) -> impl Fn(char) -> bool {
        let (open, close) = surrounds;
        move |ch| ch == open || ch == close
    }

    fn has_conflicts(&self, text: &str) -> bool {
        text.chars().any(Self::get_conflict_char_fn(self.get_surround_chars()))
    }

    fn escape_to<W: SimpleWrite>(&self, text: &str, out: &mut Output<W>) {
        let surrounds = self.get_surround_chars();
        let conflict_char_fn = Self::get_conflict_char_fn(surrounds);
        let (open, close) = surrounds;

        out.write_char(open);
        for ch in text.chars() {
            if conflict_char_fn(ch) {
                out.write_char('\\');
            }
            out.write_char(ch);
        }
        out.write_char(close);
    }
}

/// Whether the URL can't be a link destination on its own. See <https://spec.commonmark.org/0.31.2/#link-destination>.
fn needs_angle_brackets(url: &str) -> bool {
    let mut open_parens = 0;
    for ch in url.chars() {
        match ch {
            '(' => open_parens += 1,
            ')' if open_parens == 0 => return true,
            ')' => open_parens -= 1,
            _ if ch == ' ' || ch.is_ascii_control() => return true,
            _ => {}
        }
    }
    open_parens > 0 || url.is_empty() || url.starts_with('<')
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::util::output::Output;
    use crate::util::utils_for_test::*;

    mod title_quoting {
        use super::*;

        variants_checker!(TITLE_QUOTING_CHECKER = TitleQuote { Double, Single, Paren });

        #[test]
        fn bareword_uses_double() {
            check("foo", "\"foo\"");
        }

        #[test]
        fn has_double_quotes() {
            check("foo\"bar", "'foo\"bar'");
        }

        #[test]
        fn has_double_quotes_and_singles() {
            check("foo'\"bar", "(foo'\"bar)");
        }

        #[test]
        fn has_only_single_quotes() {
            check("foo'bar", "\"foo'bar\"");
        }

        #[test]
        fn has_all_delimiters() {
            check("foo('\")bar", "\"foo('\\\")bar\"");
        }

        fn check(input: &str, expected: &str) {
            let strategy = TitleQuote::find_best_strategy(input);
            TITLE_QUOTING_CHECKER.see(&strategy);

            // +1 to give room for some quotes
            let mut writer = Output::without_text_wrapping(String::with_capacity(input.len() + 4));
            strategy.escape_to(input, &mut writer);
            let actual = writer.take_underlying().unwrap();
            assert_eq!(&actual, expected);
        }
    }

    mod inline_code {
        use super::*;

        #[test]
        fn round_trip_no_backticks() {
            round_trip_inline("hello world");
        }

        #[test]
        fn round_trip_one_backtick() {
            round_trip_inline("hello ` world");
        }

        #[test]
        fn round_trip_one_backtick_at_start() {
            round_trip_inline("`hello");
        }

        #[test]
        fn round_trip_one_backtick_at_end() {
            round_trip_inline("hello `");
        }

        #[test]
        fn round_trip_three_backticks() {
            round_trip_inline("hello ``` world");
        }

        #[test]
        fn round_trip_three_backticks_at_end() {
            round_trip_inline("hello `");
        }

        #[test]
        fn round_trip_three_backticks_at_start() {
            round_trip_inline("`hello");
        }

        #[test]
        fn round_trip_surrounding_whitespace() {
            round_trip_inline_to(" hello ", "hello");
        }

        #[test]
        fn round_trip_backtick_and_surrounding_whitespace() {
            round_trip_inline_to(" hello`world ", "hello`world");
        }

        fn round_trip_inline_to(orig: &str, expect: &str) {
            round_trip(
                &Inline::Text(Text {
                    variant: TextVariant::Code,
                    value: orig.to_string(),
                }),
                &Inline::Text(Text {
                    variant: TextVariant::Code,
                    value: expect.to_string(),
                }),
            );
        }

        fn round_trip_inline(inline_str: &str) {
            round_trip_inline_to(inline_str, inline_str);
        }
    }

    mod link_description {
        use super::*;

        #[test]
        fn simple() {
            check_link_description("hello, world", "hello, world");
        }

        #[test]
        fn matched_brackets() {
            check_link_description("link [foo [bar]]", "link [foo [bar]]");
        }

        #[test]
        fn unmatched_opening_brackets() {
            check_link_description("link [foo bar", "link \\[foo bar");
        }

        #[test]
        fn unmatched_closing_brackets() {
            check_link_description("link foo] bar", "link foo\\] bar");
        }

        #[test]
        fn matched_and_unmatched_brackets() {
            check_link_description("link [foo [bar]", "link \\[foo [bar]");
        }

        fn check_link_description(input_description: &str, expected: &str) {
            check_link(
                input_description,
                "https://www.example.com",
                None,
                None,
                format!("[{expected}](https://www.example.com)"),
            );
        }
    }

    mod links {
        use super::*;

        #[test]
        fn link_text_is_long() {
            // Wrap at 45 chars. Both the description and the URLs are shorter than
            // 45 chars, but together they're 50 chars. So, if we went by normal wrapping, the link
            // would wrap. But, wrapping is disabled within links

            //                                      1         2         3         4
            //  Whitespace split: 12345678 12345678901234567890123456789012345678901
            //                             1         2         3         4         5
            //  Total:            12345678901234567890123456789012345678901234567890
            let expected: &str = "[19-char description](http://example.com/27-chars)";
            check_link(
                "19-char description",
                "http://example.com/27-chars",
                None,
                Some(45),
                expected,
            )
        }
    }

    mod link_url {
        use super::*;

        #[test]
        fn no_brackets_needed() {
            check_link_url("https://example.com/a_(b)?<c>", None, "https://example.com/a_(b)?<c>");
        }

        #[test]
        fn spaces() {
            check_link_url("my file.md", None, "<my file.md>");
        }

        #[test]
        fn spaces_and_title() {
            check_link_url("my file.md", Some("title"), r#"<my file.md> "title""#);
        }

        #[test]
        fn unbalanced_parens() {
            check_link_url("a(b", None, "<a(b>");
            check_link_url("a)b(c", None, "<a)b(c>");
        }

        #[test]
        fn starts_with_angle_bracket() {
            check_link_url("<a>", None, r"<\<a\>>");
        }

        #[test]
        fn spaces_and_backslashes() {
            check_link_url(r"my files\", None, r"<my files\\>");
        }

        #[test]
        fn empty() {
            check_link_url("", None, "");
        }

        #[test]
        fn empty_with_title() {
            check_link_url("", Some("title"), r#"<> "title""#);
        }

        /// Also checks that parsing the Markdown gives the same link.
        fn check_link_url(url: &str, title: Option<&str>, expected: &str) {
            let title = title.map(str::to_string);
            check_link("text", url, title.clone(), None, format!("[text]({expected})"));

            let link = Inline::Link(Link::Standard(StandardLink {
                display: vec![mdq_inline!("text")],
                link: LinkDefinition {
                    url: url.to_string(),
                    title,
                    reference: LinkReference::Inline,
                },
            }));
            round_trip(&link, &link);
        }
    }

    mod img_alt {
        use super::*;

        #[test]
        fn simple() {
            check_img_alt("hello, world", "hello, world");
        }

        #[test]
        fn matched_brackets() {
            check_img_alt("link [foo [bar]]", "link [foo [bar]]");
        }

        #[test]
        fn unmatched_opening_brackets() {
            check_img_alt("link [foo bar", "link \\[foo bar");
        }

        #[test]
        fn unmatched_closing_brackets() {
            check_img_alt("link foo] bar", "link foo\\] bar");
        }

        #[test]
        fn matched_and_unmatched_brackets() {
            check_img_alt("link [foo [bar]", "link \\[foo [bar]");
        }

        fn check_img_alt(input_description: &str, expected: &str) {
            let mut output = Output::without_text_wrapping(String::new());
            let ctx = MdContext::empty();
            let mut writer = MdInlinesWriter::new(
                &ctx,
                InlineElemOptions {
                    link_format: LinkTransform::Keep,
                    renumber_footnotes: false,
                },
                &[], // don't need to care about the nodes here
            );
            let link = Inline::Image(Image {
                alt: input_description.to_string(),
                link: LinkDefinition {
                    url: "https://www.example.com".to_string(),
                    title: None,
                    reference: LinkReference::Inline,
                },
            });
            writer.write_paragraph(&mut output, [&link], true);

            assert_eq!(
                output.take_underlying().unwrap(),
                format!("![{expected}](https://www.example.com)")
            );
        }
    }

    #[test]
    fn long_footnote_chain() {
        let MdDoc { roots, ctx: _ } =
            MdDoc::parse("[link][]\n\n[link]: https://example.com", &ParseOptions::gfm()).unwrap();
        let ctx = MdContext::with_long_footnote_chain(roots);
        let mut writer = MdInlinesWriter::new(
            &ctx,
            InlineElemOptions {
                link_format: LinkTransform::Keep,
                renumber_footnotes: false,
            },
            &[],
        );
        let start = Inline::Footnote("0".into());
        writer.write_paragraph(&mut Output::without_text_wrapping(String::new()), [&start], true);

        assert_eq!(writer.count_pending_footnotes(), 20_001);
        assert_eq!(writer.count_pending_links(), 1);
    }

    /// The links all have the same label, so only the first one gets added.
    #[test]
    fn footnote_links_in_document_order() {
        let parse = |md: &str| MdDoc::parse(md, &ParseOptions::gfm()).unwrap().roots;
        let mut body = parse("[link]\n\n[link]: /first");
        body.extend(parse("[link]\n\n[link]: /second"));
        let ctx = MdContext::empty()
            .with("1", parse("**[^2] [link]**\n\n[^2]: body\n\n[link]: /third"))
            .with("2", body);
        let mut writer = MdInlinesWriter::new(&ctx, InlineElemOptions::default(), &[]);
        let start = Inline::Footnote("1".into());
        writer.write_paragraph(&mut Output::without_text_wrapping(String::new()), [&start], true);

        let links = writer.drain_pending_links();
        let urls: Vec<_> = links.iter().map(|(_, link)| link.url).collect();
        assert_eq!(urls, ["/first"]);
    }

    /// Not a pure unit test; semi-integ. Checks that writing an inline to markdown and then parsing
    /// that markdown results in the original inline.
    fn round_trip(orig: &Inline, expect: &Inline) {
        let mut output = Output::without_text_wrapping(String::new());
        let ctx = MdContext::empty();
        let mut writer = MdInlinesWriter::new(
            &ctx,
            InlineElemOptions {
                link_format: LinkTransform::Keep,
                renumber_footnotes: false,
            },
            &[], // don't need to care about the nodes here
        );
        writer.write_paragraph(&mut output, [orig], true);
        let md_str = output.take_underlying().unwrap();

        let options = ParseOptions::gfm();
        let md_tree = MdDoc::parse(&md_str, &options).unwrap().roots;

        unwrap!(&md_tree[0], MdElem::Paragraph(p));
        let parsed = get_only(&p.body);
        assert_eq!(parsed, expect);
    }

    fn check_link(
        input_description: &str,
        input_url: &str,
        link_title: Option<String>,
        text_width: Option<usize>,
        expected: impl ToString,
    ) {
        let mut output = Output::new(String::new(), text_width);
        let ctx = MdContext::empty();
        let mut writer = MdInlinesWriter::new(
            &ctx,
            InlineElemOptions {
                link_format: LinkTransform::Keep,
                renumber_footnotes: false,
            },
            &[], // don't need to care about the nodes here
        );
        let link = Inline::Link(Link::Standard(StandardLink {
            display: vec![Inline::Text(Text {
                variant: TextVariant::Plain,
                value: input_description.to_string(),
            })],
            link: LinkDefinition {
                url: input_url.to_string(),
                title: link_title,
                reference: LinkReference::Inline,
            },
        }));

        writer.write_paragraph(&mut output, [&link], true);

        assert_eq!(output.take_underlying().unwrap(), expected.to_string());
    }

    #[test]
    fn escape_unbalanced_brackets_mixed_and_large() {
        check_link(
            "][a[b]c][[",
            "https://example.com",
            None,
            None,
            r"[\][a[b]c]\[\[](https://example.com)",
        );
        let count = 50_000;
        let many_open = "[".repeat(count);
        let expected_escaped = format!("[{}](https://example.com)", r"\[".repeat(count));
        check_link(&many_open, "https://example.com", None, None, expected_escaped);
    }
}
