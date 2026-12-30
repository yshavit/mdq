use crate::md_elem::elem::FrontMatterVariant;
use crate::md_elem::{MdContext, MdDoc, MdElem};
use crate::query::ParseError;
use crate::select::{MatchReplace, Result, SelectorAdapter};

/// The completion state that a [`ListItemMatcher`] looks for.
#[derive(Copy, Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ListItemTask {
    /// `- [x] foo`
    Selected,
    /// `- [ ] foo`
    Unselected,
    /// `- [?] foo`
    Either,
    /// `- foo`
    None,
}

/// matcher for [`Selector::ListItem`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct ListItemMatcher {
    /// Whether this matches an ordered list (`1. foo`) or an unordered one (`- foo`).
    pub ordered: bool,
    /// Whether this matches a task list (`- [ ] foo`), and if so, what completion state matches.
    ///
    /// Tasks are typically unordered, but may also be ordered (`1. [ ] foo`).
    pub task: ListItemTask,
    pub matcher: MatchReplace,
}

impl ListItemMatcher {
    /// Create a matcher for an ordered or unordered list item.
    pub fn new(ordered: bool, task: ListItemTask, matcher: MatchReplace) -> Self {
        Self { ordered, task, matcher }
    }
}

/// The part of each matching section to return.
#[derive(Copy, Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SectionPart {
    /// The heading and its body.
    Whole,
    /// The body as a document, including any nested sections.
    Body,
    /// The heading's inline content as a paragraph.
    Heading,
}

/// matcher for [`Selector::Section`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct SectionMatcher {
    pub part: SectionPart,
    pub title: MatchReplace,
    /// The minimum level to match, inclusive. In other words, matches sections whose `h<n>` has $n ≥ level_min$.
    ///
    /// For example, `##` matches `level_min: 2` and `level_min: 3`, but not `level_min: 1`.
    ///
    /// If absent, all levels match (as far as `level_min` is concerned).
    pub level_min: Option<u8>,
    /// The max level to match, inclusive. In other words, matches sections whose `h<n>` has $n ≤ level_max$.
    ///
    /// For example, `##` matches `level_max: 1` and `level_max: 2`, but not `level_max: 3`.
    ///
    /// If absent, all levels match (as far as `level_max` is concerned).
    pub level_max: Option<u8>,
}

impl SectionMatcher {
    /// Create a section matcher with optional inclusive level bounds.
    pub fn new(title: MatchReplace, level_min: Option<u8>, level_max: Option<u8>) -> Self {
        Self {
            part: SectionPart::Whole,
            title,
            level_min,
            level_max,
        }
    }
}

/// matcher for both [`Selector::Link`] and [`Selector::Image`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct LinklikeMatcher {
    pub display_matcher: MatchReplace,
    pub url_matcher: MatchReplace,
}

impl LinklikeMatcher {
    /// Create a matcher for the visible text and URL of a link or image.
    pub fn new(display_matcher: MatchReplace, url_matcher: MatchReplace) -> Self {
        Self {
            display_matcher,
            url_matcher,
        }
    }
}

/// matcher for [`Selector::BlockQuote`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct BlockQuoteMatcher {
    pub text: MatchReplace,
}

impl BlockQuoteMatcher {
    /// Create a matcher for block quote text.
    pub fn new(text: MatchReplace) -> Self {
        Self { text }
    }
}

/// matcher for [`Selector::Html`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct HtmlMatcher {
    pub html: MatchReplace,
}

impl HtmlMatcher {
    /// Create a matcher for HTML content.
    pub fn new(html: MatchReplace) -> Self {
        Self { html }
    }
}

/// matcher for [`Selector::Paragraph`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct ParagraphMatcher {
    pub text: MatchReplace,
}

impl ParagraphMatcher {
    /// Create a matcher for paragraph text.
    pub fn new(text: MatchReplace) -> Self {
        Self { text }
    }
}

/// matcher for [`Selector::CodeBlock`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct CodeBlockMatcher {
    pub language: MatchReplace,
    pub contents: MatchReplace,
}

impl CodeBlockMatcher {
    /// Create a matcher for a code block language and contents.
    pub fn new(language: MatchReplace, contents: MatchReplace) -> Self {
        Self { language, contents }
    }
}

/// matcher for [`Selector::FrontMatter`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct FrontMatterMatcher {
    pub variant: Option<FrontMatterVariant>,
    pub text: MatchReplace,
}

impl FrontMatterMatcher {
    /// Create a front matter matcher, optionally limited to one format.
    pub fn new(variant: Option<FrontMatterVariant>, text: MatchReplace) -> Self {
        Self { variant, text }
    }
}

/// matcher for [`Selector::Table`]
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct TableMatcher {
    pub headers: MatchReplace,
    pub rows: MatchReplace,
}

impl TableMatcher {
    /// Create a matcher for table headers and rows.
    pub fn new(headers: MatchReplace, rows: MatchReplace) -> Self {
        Self { headers, rows }
    }
}

/// The in-memory equivalent of mdq's selector query string.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub enum Selector {
    /// `foo | bar`
    Chain(Vec<Self>),
    /// `# section title`
    Section(SectionMatcher),
    /// `1. ordered` or `- unordered` lists, or `- [ ] tasks`
    ListItem(ListItemMatcher),
    /// `[some](https://example.com/url)`
    Link(LinklikeMatcher),
    /// `![alt](https://example.com/image.png)`
    Image(LinklikeMatcher),
    /// `> block quote`
    BlockQuote(BlockQuoteMatcher),
    /// ` ```language contents `
    CodeBlock(CodeBlockMatcher),
    /// `+++ front matter`
    FrontMatter(FrontMatterMatcher),
    /// `</> html-tags`
    Html(HtmlMatcher),
    /// `P: paragraph text`
    Paragraph(ParagraphMatcher),
    /// `:-: headers :-: rows`
    Table(TableMatcher),
}

impl Selector {
    /// Filter (and possibly manipulate) [`MdElem`]s in the provided [`MdDoc`] according to this selector.
    ///
    /// For each element of the `nodes` argument, if that element matches this selector, it will be returned in the
    /// result. Otherwise, this method will recurse into that node's children and match against them, and so on. This
    /// also means that each element may turn into multiple elements in the result, if multiple of its children match.
    /// If an element _and_ its children (or other descendants) match, the result will only include that parent.
    ///
    /// This may return an empty `Vec`. That's not an error per se; it just means that none of the elements matched.
    ///
    /// The result also includes an [`MdContext`] that you can use with [`MdWriter`](crate::output::MdWriter).
    pub fn find_nodes(self, doc: MdDoc) -> Result<(Vec<MdElem>, MdContext)> {
        let MdDoc { ctx, roots } = doc;
        let result_elems = SelectorAdapter::try_from(self)?.find_nodes(&ctx, vec![MdElem::Doc(roots)])?;
        Ok((result_elems, ctx))
    }
}

impl TryFrom<&'_ str> for Selector {
    type Error = ParseError;

    fn try_from(value: &'_ str) -> std::result::Result<Self, Self::Error> {
        Selector::try_parse(value).map_err(ParseError::new)
    }
}

impl TryFrom<&'_ String> for Selector {
    type Error = ParseError;

    fn try_from(value: &'_ String) -> std::result::Result<Self, Self::Error> {
        Selector::try_from(value.as_str())
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::md_elem::elem::{Inline, Section, Text, TextVariant};
    use crate::select::{MatchReplace, Matcher, SectionMatcher};

    #[test]
    fn oversized_text_matcher_fails_on_empty_doc() {
        // Enough to exceed fancy-regex's default 10 MiB NFA limit when case-insensitive (`(?i)`).
        let oversized = MatchReplace {
            matcher: Matcher::Text {
                case_sensitive: false,
                anchor_start: false,
                text: "a".repeat(2_000_000),
                anchor_end: false,
            },
            replacement: None,
        };
        let selector = Selector::Section(SectionMatcher::new(oversized, None, None));

        // Sanity check: against a doc WITH a section, this returns Err.
        let doc_with_section = MdDoc {
            ctx: MdContext::empty(),
            roots: vec![MdElem::Section(Section {
                depth: 1,
                title: vec![Inline::Text(Text {
                    variant: TextVariant::Plain,
                    value: "hello".to_string(),
                })],
                body: vec![],
            })],
        };
        assert!(selector.clone().find_nodes(doc_with_section).is_err());

        let empty_doc = MdDoc {
            ctx: MdContext::empty(),
            roots: vec![],
        };
        let err = selector
            .find_nodes(empty_doc)
            .expect_err("expected oversized text matcher to fail even on an empty document");
        assert!(err.to_string().contains("error building NFA"));
    }

    #[test]
    fn oversized_text_matcher_fails_when_section_level_mismatches() {
        let oversized = MatchReplace {
            matcher: Matcher::Text {
                case_sensitive: false,
                anchor_start: false,
                text: "a".repeat(2_000_000),
                anchor_end: false,
            },
            replacement: None,
        };
        // Only matches h2+, while the document has an h1.
        let selector = Selector::Section(SectionMatcher::new(oversized, Some(2), None));
        let doc_with_h1 = MdDoc {
            ctx: MdContext::empty(),
            roots: vec![MdElem::Section(Section {
                depth: 1,
                title: vec![Inline::Text(Text {
                    variant: TextVariant::Plain,
                    value: "hello".to_string(),
                })],
                body: vec![],
            })],
        };

        let err = selector
            .find_nodes(doc_with_h1)
            .expect_err("expected oversized text matcher to fail even when section level misses");
        assert!(err.to_string().contains("error building NFA"));
    }
}
