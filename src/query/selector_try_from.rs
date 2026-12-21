use crate::md_elem::elem::FrontMatterVariant;
use crate::query::pest::Rule;
use crate::query::traversal::{ByRule, OneOf, OnePair, PairMatcher};
use crate::query::traversal_composites::{
    BlockQuoteTraverser, CodeBlockTraverser, FrontMatterTraverser, HtmlTraverser, LinkTraverser, ListItemTraverser,
    ParagraphTraverser, SectionResults, SectionTraverser, TableTraverser,
};
use crate::query::{DetachedSpan, InnerParseError, Pair, Pairs, Query};
use crate::select::{
    BlockQuoteMatcher, CodeBlockMatcher, FrontMatterMatcher, HtmlMatcher, LinklikeMatcher, ListItemMatcher,
    ListItemTask, MatchReplace, Matcher, ParagraphMatcher, SectionMatcher, SectionPart, Selector, TableMatcher,
};

impl Selector {
    fn new_from_pairs(root: Pairs) -> Result<Self, InnerParseError> {
        // Get "all" the selector chains; there should be at most 1.
        let selector_chains = ByRule::new(Rule::selector_chain).find_all_in(root);
        let mut selectors: Vec<Self> = Vec::new();
        for chain in selector_chains {
            // within the chain, get the selectors; for each one, get its inners (there should be exactly one) and get
            // its selector.
            let selector_inners = ByRule::new(Rule::selector).find_all_in(chain.into_inner());
            for selector_pair in selector_inners {
                let selector = Self::find_selector(selector_pair)?;
                selectors.push(selector);
            }
        }
        Ok(match selectors.len() {
            1 => selectors.into_iter().next().unwrap(),
            _ => Self::Chain(selectors),
        })
    }
}

impl Selector {
    pub(crate) fn try_parse(value: &'_ str) -> Result<Self, InnerParseError> {
        let parsed: Pairs = Query::parse(value).map_err(InnerParseError::from)?;
        let parsed_selectors = Selector::new_from_pairs(parsed)?;
        Ok(parsed_selectors)
    }

    fn find_selector(root: Pair) -> Result<Self, InnerParseError> {
        let span = DetachedSpan::from(&root);
        let to_parse_error = |es: String| InnerParseError::Other(span, es);

        let (as_rule, children) = (root.as_rule(), root.into_inner());

        match as_rule {
            Rule::select_section => {
                let SectionResults {
                    section_part,
                    title,
                    level_min,
                    level_comma,
                    level_max,
                } = SectionTraverser::traverse(children);
                let part = match section_part.take().map_err(to_parse_error)?.map(|pair| pair.as_str()) {
                    None => SectionPart::Whole,
                    Some("body") => SectionPart::Body,
                    Some("heading") => SectionPart::Heading,
                    Some(_) => unreachable!("section_part only accepts body or heading"),
                };
                let title = MatchReplace::try_from(title.take().map_err(to_parse_error)?)?;

                fn parse_level(span: DetachedSpan, ast: OnePair) -> Result<Option<u8>, InnerParseError> {
                    match ast.take().map_err(|es| InnerParseError::Other(span, es))? {
                        None => Ok(None),
                        Some(pair) => {
                            let pair_span = DetachedSpan::from(pair.as_span());
                            let val = pair.as_str();
                            let try_u8: u8 = pair
                                .as_str()
                                .parse()
                                .map_err(|_| InnerParseError::Other(pair_span, format!("not a valid number: {val}")))?;
                            if try_u8 == 0 || try_u8 > 6 {
                                Err(InnerParseError::Other(pair_span, "expected digit 1 - 6".to_string()))
                            } else {
                                Ok(Some(try_u8))
                            }
                        }
                    }
                }

                let level_min = parse_level(span, level_min)?;
                let level_comma = level_comma.take().map_err(to_parse_error)?;
                let mut level_max = parse_level(span, level_max)?;

                // Check some special cases
                match (level_min.is_some(), level_comma, level_max.is_some()) {
                    (false, Some(level_comma), false) => {
                        // If there's no min or max, but there is a comma, that's an error on the comma.
                        // e.g.: "#{,}"
                        let comma_span = DetachedSpan::from(level_comma.as_span());
                        return Err(InnerParseError::Other(comma_span, "expected digit 1 - 6".to_string()));
                    }
                    (true, None, false) => {
                        // If only level_min is set, and there's no comma, set level_max = level_min
                        // e.g.: "#{1}"
                        level_max = level_min;
                    }
                    _ => {}
                }

                Ok(Self::Section(SectionMatcher {
                    part,
                    title,
                    level_min,
                    level_max,
                }))
            }
            Rule::select_list_item => {
                let res = ListItemTraverser::traverse(children);
                let ordered = res.list_ordered.is_present();
                let task = if res.task_checked.is_present() {
                    ListItemTask::Selected
                } else if res.task_unchecked.is_present() {
                    ListItemTask::Unselected
                } else if res.task_either.is_present() {
                    ListItemTask::Either
                } else {
                    ListItemTask::None
                };
                let m = res.contents.take().map_err(to_parse_error)?;
                let matcher = MatchReplace::try_from(m)?;
                Ok(Self::ListItem(ListItemMatcher { ordered, task, matcher }))
            }
            Rule::select_link => {
                let res = LinkTraverser::traverse(children);
                let display_matcher = MatchReplace::try_from(res.display_text.take().map_err(to_parse_error)?)?;
                let url_matcher = MatchReplace::try_from(res.url_text.take().map_err(to_parse_error)?)?;
                let link_matcher = LinklikeMatcher {
                    display_matcher,
                    url_matcher,
                };
                if res.image_start.is_present() {
                    Ok(Self::Image(link_matcher))
                } else {
                    Ok(Self::Link(link_matcher))
                }
            }
            Rule::select_block_quote => {
                let res = BlockQuoteTraverser::traverse(children);
                let text = MatchReplace::try_from(res.text.take().map_err(to_parse_error)?)?;
                Ok(Self::BlockQuote(BlockQuoteMatcher { text }))
            }
            Rule::select_code_block => {
                let res = CodeBlockTraverser::traverse(children);
                let language_matcher = MatchReplace::try_from(res.language.take().map_err(to_parse_error)?)?;
                let contents_matcher = MatchReplace::try_from(res.text.take().map_err(to_parse_error)?)?;
                Ok(Self::CodeBlock(CodeBlockMatcher {
                    language: language_matcher,
                    contents: contents_matcher,
                }))
            }
            Rule::select_front_matter => {
                let res = FrontMatterTraverser::traverse(children);
                let variant_pair = res.variant.take().map_err(to_parse_error)?;
                let variant_matcher = match variant_pair {
                    None => None,
                    Some(variant_pair) => match variant_pair.as_str() {
                        "" => None,
                        "toml" => Some(FrontMatterVariant::Toml),
                        "yaml" => Some(FrontMatterVariant::Yaml),
                        other => {
                            let span = DetachedSpan::from(&variant_pair);
                            return Err(InnerParseError::Other(
                                span,
                                format!(r#"front matter language must be "toml" or "yaml". Found {other:?}."#),
                            ));
                        }
                    },
                };
                let body_matcher = MatchReplace::try_from(res.text.take().map_err(to_parse_error)?)?;
                Ok(Self::FrontMatter(FrontMatterMatcher {
                    variant: variant_matcher,
                    text: body_matcher,
                }))
            }
            Rule::select_html => {
                let res = HtmlTraverser::traverse(children);
                let html = MatchReplace::try_from(res.text.take().map_err(to_parse_error)?)?;
                Ok(Self::Html(HtmlMatcher { html }))
            }
            Rule::select_paragraph => {
                let res = ParagraphTraverser::traverse(children);
                let text = MatchReplace::try_from(res.text.take().map_err(to_parse_error)?)?;
                Ok(Self::Paragraph(ParagraphMatcher { text }))
            }
            Rule::select_table => {
                let res = TableTraverser::traverse(children);
                let column_matcher_span = res.column.take().map_err(to_parse_error)?;
                let detached_span = match &column_matcher_span {
                    None => span,
                    Some(column_matcher_span) => DetachedSpan::from(column_matcher_span),
                };
                let column_matcher = MatchReplace::try_from(column_matcher_span)?;
                if matches!(column_matcher.matcher, Matcher::Any { explicit: false }) {
                    return Err(InnerParseError::Other(
                        detached_span,
                        "table column matcher cannot empty; use an explicit \"*\"".to_string(),
                    ));
                }
                let row_matcher = MatchReplace::try_from(res.row.take().map_err(to_parse_error)?)?;
                Ok(Self::Table(TableMatcher {
                    headers: column_matcher,
                    rows: row_matcher,
                }))
            }
            _ => {
                // We only expect to get here if we hit the Rule::selector rule. In that case, traversing the inners
                // (there should only be one) will get us the actual, concrete selector for this selector union.
                let mut one = OneOf::default();
                for child in children {
                    let found_in_child = Self::find_selector(child)?;
                    one.store(found_in_child);
                }
                let maybe = one.take().map_err(to_parse_error)?;
                Ok(maybe.unwrap())
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::query::pest::{Query, StringVariant};
    use crate::query::traversal::OneOf;
    use crate::query::Error;
    use pest::error::ErrorVariant;
    use pest::Span;
    use std::cmp::{max, min};

    impl Matcher {
        pub(crate) fn parse(variant: StringVariant, query_str: &str) -> Result<(MatchReplace, &str), InnerParseError> {
            let parse_attempt = variant.parse(query_str);
            let (only_pair, remaining) = match parse_attempt {
                Err(err) => {
                    let ErrorVariant::ParsingError { positives, .. } = &err.pest_error.variant else {
                        return Err(err.into());
                    };
                    // See what this thing tried to parse. If it failed at trying to parse the string variant itself,
                    // it didn't consume any input; just return an empty parse. Otherwise, it found something to parse,
                    // but that something is invalid -- that's a real error.
                    // This is basically equivalent to a `string_variant?` usage in the grammar.
                    match positives.as_slice() {
                        &[only] if only == variant.as_rule() => (None, query_str),
                        _ => return Err(err.into()),
                    }
                }
                Ok((top, remaining)) => {
                    let mut span = DetachedSpan::default();
                    let mut one_of = OneOf::default();
                    for pair in top {
                        let pair_span = pair.as_span();
                        span.start = min(span.start, pair_span.start());
                        span.end = max(span.end, pair_span.start());
                        one_of.store(pair);
                    }
                    let matcher = one_of.take().map_err(|msg| InnerParseError::Other(span, msg))?;
                    (matcher, remaining)
                }
            };
            let matcher = MatchReplace::try_from(only_pair)?;
            Ok((matcher, remaining))
        }
    }

    mod chaining {
        use super::*;

        #[test]
        fn totally_empty() {
            find_empty_chain("");
        }

        #[test]
        fn only_spaces() {
            find_empty_chain("");
        }

        #[test]
        fn only_one_pipe() {
            find_empty_chain("|");
        }

        #[test]
        fn only_multiple_pipes() {
            find_empty_chain("|| |");
        }

        #[test]
        fn prefix_chaining() {
            find_selector(
                "| #",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: None,
                    level_max: None,
                }),
            )
        }

        #[test]
        fn suffix_chaining() {
            find_selector(
                "# |",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: None,
                    level_max: None,
                }),
            )
        }

        #[test]
        fn useful_chaining() {
            find_selectors(
                "# | []()",
                Selector::Chain(vec![
                    Selector::Section(SectionMatcher {
                        part: SectionPart::Whole,
                        title: without_replace(Matcher::Any { explicit: false }),
                        level_min: None,
                        level_max: None,
                    }),
                    Selector::Link(LinklikeMatcher {
                        display_matcher: without_replace(Matcher::Any { explicit: false }),
                        url_matcher: without_replace(Matcher::Any { explicit: false }),
                    }),
                ]),
            );
        }

        #[test]
        fn empty_intermediate_chains() {
            find_selectors(
                "# || | []()",
                Selector::Chain(vec![
                    Selector::Section(SectionMatcher {
                        part: SectionPart::Whole,
                        title: without_replace(Matcher::Any { explicit: false }),
                        level_min: None,
                        level_max: None,
                    }),
                    Selector::Link(LinklikeMatcher {
                        display_matcher: without_replace(Matcher::Any { explicit: false }),
                        url_matcher: without_replace(Matcher::Any { explicit: false }),
                    }),
                ]),
            );
        }
    }

    mod section {
        use super::*;
        use indoc::indoc;

        #[test]
        fn section_no_matcher() {
            find_selector(
                "#",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: None,
                    level_max: None,
                }),
            );
        }

        #[test]
        fn section_with_matcher() {
            find_selector(
                "# foo",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: matcher_text(false, "foo", false),
                    level_min: None,
                    level_max: None,
                }),
            );
        }

        #[test]
        fn section_with_exact_level() {
            find_selector(
                "#{2}",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: Some(2),
                    level_max: Some(2),
                }),
            );
        }

        #[test]
        fn section_with_min_level_and_comma() {
            find_selector(
                "#{2,}",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: Some(2),
                    level_max: None,
                }),
            );
        }

        #[test]
        fn section_with_max_level() {
            find_selector(
                "#{,2}",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: without_replace(Matcher::Any { explicit: false }),
                    level_min: None,
                    level_max: Some(2),
                }),
            );
        }

        #[test]
        fn section_parts_with_levels() {
            for (query, part, level_min, level_max) in [
                ("#{2,4;body}", SectionPart::Body, Some(2), Some(4)),
                ("#{ body ; 2, }", SectionPart::Body, Some(2), None),
                ("#{2,;body}", SectionPart::Body, Some(2), None),
                ("#{,2 ; heading}", SectionPart::Heading, None, Some(2)),
                ("#{heading;3}", SectionPart::Heading, Some(3), Some(3)),
            ] {
                find_selector(
                    query,
                    Selector::Section(SectionMatcher {
                        part,
                        title: without_replace(Matcher::Any { explicit: false }),
                        level_min,
                        level_max,
                    }),
                );
            }
        }

        #[test]
        fn invalid_section_modifiers() {
            for query in [
                "#{body;heading}",
                "#{body;body}",
                "#{heading;heading}",
                "#{unknown}",
                "#{2;3}",
                "#{2,4;,5}",
                "#{body;}",
                "#{;body}",
                "#{body;2;heading}",
                "#{body;7}",
                "#{,;heading}",
            ] {
                assert!(Selector::try_parse(query).is_err(), "accepted {query}");
            }
        }

        #[test]
        fn section_with_just_comma() {
            expect_parse_error(
                "#{,}",
                indoc! {r#"
                     --> 1:3
                      |
                    1 | #{,}
                      |   ^
                      |
                      = expected digit 1 - 6"#},
            );
        }

        #[test]
        fn section_with_level_and_matcher() {
            find_selector(
                "#{,2} fizz",
                Selector::Section(SectionMatcher {
                    part: SectionPart::Whole,
                    title: matcher_text(false, "fizz", false),
                    level_min: None,
                    level_max: Some(2),
                }),
            );
        }

        #[test]
        fn section_level_too_high() {
            expect_parse_error(
                "#{7}",
                indoc! {r#"
                     --> 1:3
                      |
                    1 | #{7}
                      |   ^
                      |
                      = expected digit 1 - 6"#},
            );
        }

        #[test]
        fn section_level_multi_digit() {
            expect_parse_error(
                "#{11}",
                indoc! {r#"
                     --> 1:3
                      |
                    1 | #{11}
                      |   ^^
                      |
                      = expected digit 1 - 6"#},
            );
        }
    }

    mod list_item {
        use super::*;
        use indoc::indoc;

        #[test]
        fn unordered_list_item_no_matcher() {
            find_selector(
                "-",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::None,
                    matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn unordered_list_item_with_matcher() {
            find_selector(
                "- hello",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::None,
                    matcher: matcher_text(false, "hello", false),
                }),
            )
        }

        #[test]
        fn unordered_list_item_with_matcher_no_space() {
            expect_parse_error(
                "-hello",
                indoc! {r#"
                     --> 1:2
                      |
                    1 | -hello
                      |  ^---
                      |
                      = expected end of input or space"#},
            );
        }

        #[test]
        fn ordered_list_item_no_matcher() {
            find_selector(
                "1.",
                Selector::ListItem(ListItemMatcher {
                    ordered: true,
                    task: ListItemTask::None,
                    matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn ordered_list_item_with_matcher() {
            find_selector(
                "1. world",
                Selector::ListItem(ListItemMatcher {
                    ordered: true,
                    task: ListItemTask::None,
                    matcher: matcher_text(false, "world", false),
                }),
            )
        }

        #[test]
        fn ordered_list_item_with_matcher_anchored() {
            find_selector(
                "1. ^ world $",
                Selector::ListItem(ListItemMatcher {
                    ordered: true,
                    task: ListItemTask::None,
                    matcher: matcher_text(true, "world", true),
                }),
            )
        }

        #[test]
        fn unordered_unchecked_task() {
            find_selector(
                "- [ ]",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::Unselected,
                    matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn unordered_checked_task() {
            find_selector(
                "- [x]",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::Selected,
                    matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn unordered_either_task() {
            find_selector(
                "- [?]",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::Either,
                    matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn task_cannot_have_extra_spaces() {
            expect_parse_error(
                "- [  ]",
                indoc! {r#"
                 --> 1:5
                  |
                1 | - [  ]
                  |     ^---
                  |
                  = expected "]""#},
            );
        }

        #[test]
        fn unordered_task_with_matcher() {
            find_selector(
                "- [?] my task",
                Selector::ListItem(ListItemMatcher {
                    ordered: false,
                    task: ListItemTask::Either,
                    matcher: matcher_text(false, "my task", false),
                }),
            )
        }

        #[test]
        fn ordered_task() {
            find_selector(
                "1. [ ] my ordered task",
                Selector::ListItem(ListItemMatcher {
                    ordered: true,
                    task: ListItemTask::Unselected,
                    matcher: matcher_text(false, "my ordered task", false),
                }),
            )
        }
    }

    mod link {
        use super::*;

        #[test]
        fn link_no_matchers() {
            find_selector(
                "[]()",
                Selector::Link(LinklikeMatcher {
                    display_matcher: without_replace(Matcher::Any { explicit: false }),
                    url_matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn link_with_display() {
            find_selector(
                "[hello]()",
                Selector::Link(LinklikeMatcher {
                    display_matcher: matcher_text(false, "hello", false),
                    url_matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn link_with_url() {
            find_selector(
                "[](example.com)",
                Selector::Link(LinklikeMatcher {
                    display_matcher: without_replace(Matcher::Any { explicit: false }),
                    url_matcher: matcher_text(false, "example.com", false),
                }),
            )
        }

        #[test]
        fn link_with_both() {
            find_selector(
                "[click here](example.com)",
                Selector::Link(LinklikeMatcher {
                    display_matcher: matcher_text(false, "click here", false),
                    url_matcher: matcher_text(false, "example.com", false),
                }),
            )
        }

        #[test]
        fn image_no_matchers() {
            find_selector(
                "![]()",
                Selector::Image(LinklikeMatcher {
                    display_matcher: without_replace(Matcher::Any { explicit: false }),
                    url_matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn image_with_alt() {
            find_selector(
                "![alt text]()",
                Selector::Image(LinklikeMatcher {
                    display_matcher: matcher_text(false, "alt text", false),
                    url_matcher: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }
    }

    mod block_quote {
        use super::*;

        #[test]
        fn block_quote_no_matcher() {
            find_selector(
                ">",
                Selector::BlockQuote(BlockQuoteMatcher {
                    text: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn block_quote_with_text() {
            find_selector(
                "> quoted text",
                Selector::BlockQuote(BlockQuoteMatcher {
                    text: matcher_text(false, "quoted text", false),
                }),
            )
        }

        #[test]
        fn block_quote_with_anchored_text() {
            find_selector(
                "> ^start end$",
                Selector::BlockQuote(BlockQuoteMatcher {
                    text: matcher_text(true, "start end", true),
                }),
            )
        }
    }

    mod code_block {
        use super::*;

        #[test]
        fn code_block_no_matchers() {
            find_selector(
                "```",
                Selector::CodeBlock(CodeBlockMatcher {
                    language: without_replace(Matcher::Any { explicit: false }),
                    contents: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn code_block_with_only_language() {
            find_selector(
                "```rust",
                Selector::CodeBlock(CodeBlockMatcher {
                    language: matcher_text(false, "rust", false),
                    contents: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn code_block_with_only_language_and_trailing_space() {
            find_selector(
                "```rust",
                Selector::CodeBlock(CodeBlockMatcher {
                    language: matcher_text(false, "rust", false),
                    contents: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn code_block_with_only_content() {
            find_selector(
                "``` fn main()",
                Selector::CodeBlock(CodeBlockMatcher {
                    language: without_replace(Matcher::Any { explicit: false }),
                    contents: matcher_text(false, "fn main()", false),
                }),
            )
        }

        #[test]
        fn code_block_with_both() {
            find_selector(
                "```rust fn main()",
                Selector::CodeBlock(CodeBlockMatcher {
                    language: matcher_text(false, "rust", false),
                    contents: matcher_text(false, "fn main()", false),
                }),
            )
        }
    }

    mod html {
        use super::*;
        use crate::select::Regex;
        use indoc::indoc;

        #[test]
        fn html_no_matcher() {
            find_selector(
                "</>",
                Selector::Html(HtmlMatcher {
                    html: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn html_with_text() {
            let html = Matcher::Text {
                case_sensitive: true,
                anchor_start: false,
                text: "<div>".to_string(),
                anchor_end: false,
            };
            find_selector(
                "</> '<div>'",
                Selector::Html(HtmlMatcher {
                    html: without_replace(html),
                }),
            )
        }

        #[test]
        fn html_with_unquoted_text() {
            expect_parse_error(
                "</> <div>",
                indoc! {r#"
                     --> 1:5
                      |
                    1 | </> <div>
                      |     ^---
                      |
                      = expected end of input, "*", unquoted string, regex, quoted string, or "^""#},
            );
        }

        #[test]
        fn html_with_regex() {
            find_selector(
                "</> /<div.*>/",
                Selector::Html(HtmlMatcher {
                    html: without_replace(Matcher::Regex(Regex {
                        re: fancy_regex::Regex::new("<div.*>").unwrap(),
                    })),
                }),
            )
        }
    }

    mod paragraph {
        use super::*;

        #[test]
        fn paragraph_no_matcher() {
            find_selector(
                "P:",
                Selector::Paragraph(ParagraphMatcher {
                    text: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn paragraph_with_text() {
            find_selector(
                "P: some text",
                Selector::Paragraph(ParagraphMatcher {
                    text: matcher_text(false, "some text", false),
                }),
            )
        }

        #[test]
        fn paragraph_with_anchored_text() {
            find_selector(
                "P: ^start$",
                Selector::Paragraph(ParagraphMatcher {
                    text: matcher_text(true, "start", true),
                }),
            )
        }
    }

    mod table {
        use super::*;
        use indoc::indoc;

        #[test]
        fn table_no_header_matcher() {
            expect_parse_error(
                ":-: :-:",
                indoc! {r#"
                     --> 1:5
                      |
                    1 | :-: :-:
                      |     ^
                      |
                      = table column matcher cannot empty; use an explicit "*""#},
            );
        }

        #[test]
        fn table_no_spaces_at_all() {
            expect_parse_error(
                ":-::-:",
                indoc! {r#"
                     --> 1:4
                      |
                    1 | :-::-:
                      |    ^---
                      |
                      = expected space"#},
            );
        }

        #[test]
        fn table_asterisk_column() {
            find_selector(
                ":-: * :-:",
                Selector::Table(TableMatcher {
                    headers: without_replace(Matcher::Any { explicit: true }),
                    rows: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn table_with_column() {
            find_selector(
                ":-: Header :-:",
                Selector::Table(TableMatcher {
                    headers: matcher_text(false, "Header", false),
                    rows: without_replace(Matcher::Any { explicit: false }),
                }),
            )
        }

        #[test]
        fn table_with_row() {
            find_selector(
                ":-: * :-: Data",
                Selector::Table(TableMatcher {
                    headers: without_replace(Matcher::Any { explicit: true }),
                    rows: matcher_text(false, "Data", false),
                }),
            )
        }

        #[test]
        fn table_with_both() {
            find_selector(
                ":-: Header :-: Data",
                Selector::Table(TableMatcher {
                    headers: matcher_text(false, "Header", false),
                    rows: matcher_text(false, "Data", false),
                }),
            )
        }
    }

    mod invalid {
        use super::*;
        use indoc::indoc;

        #[test]
        fn just_a_string() {
            expect_parse_error(
                "hello",
                indoc! {r"
                     --> 1:1
                      |
                    1 | hello
                      | ^---
                      |
                      = expected valid query"},
            )
        }
    }

    fn find_empty_chain(query_text: &str) {
        find_selectors(query_text, Selector::Chain(Vec::new()));
    }

    fn find_selector(query_text: &str, expect: Selector) {
        find_selectors(query_text, expect)
    }

    fn find_selectors(query_text: &str, expect: Selector) {
        let pairs = Query::parse(query_text);
        let pairs = match pairs {
            Ok(pairs) => pairs,
            Err(err) => {
                panic!("{err}");
            }
        };

        let result = Selector::new_from_pairs(pairs);
        assert_eq!(result, Ok(expect));
    }

    fn expect_parse_error(query_text: &str, expect: &str) {
        let pairs = Query::parse(query_text);
        let err_msg = match pairs {
            Ok(pairs) => match Selector::new_from_pairs(pairs) {
                Ok(selector) => panic!("{selector:?}"),
                Err(InnerParseError::Pest(err)) => format!("{err}"),
                Err(InnerParseError::Other(span, message)) => {
                    let error = Error::new_from_span(Span::new(query_text, span.start, span.end).unwrap(), message);
                    format!("{error}")
                }
            },
            Err(err) => format!("{err}"),
        };
        assert_eq!(err_msg, expect);
    }

    fn matcher_text(anchor_start: bool, text: &str, anchor_end: bool) -> MatchReplace {
        without_replace(Matcher::Text {
            case_sensitive: false,
            anchor_start,
            text: text.to_string(),
            anchor_end,
        })
    }

    fn without_replace(matcher: Matcher) -> MatchReplace {
        MatchReplace {
            matcher,
            replacement: None,
        }
    }
}
