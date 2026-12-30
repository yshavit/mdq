use crate::md_elem::elem::*;
use crate::md_elem::{MdContext, MdElem};
use crate::select::string_matcher::StringMatcher;
use crate::select::{SectionMatcher, SectionPart, Select, SelectError, TrySelector};

#[derive(Debug, PartialEq)]
pub(crate) struct SectionSelector {
    part: SectionPart,
    matcher: StringMatcher,
    level_min: Option<u8>,
    level_max: Option<u8>,
}

impl TryFrom<SectionMatcher> for SectionSelector {
    type Error = SelectError;

    fn try_from(value: SectionMatcher) -> crate::select::Result<Self> {
        Ok(Self {
            part: value.part,
            matcher: StringMatcher::try_from(value.title).map_err(|e| e.to_select_error("section"))?,
            level_min: value.level_min,
            level_max: value.level_max,
        })
    }
}

impl TrySelector<Section> for SectionSelector {
    fn try_select(&self, _: &MdContext, mut item: Section) -> crate::select::Result<Select> {
        if let Some(level_min) = self.level_min {
            if item.depth < level_min {
                return Ok(Select::Miss(item.into()));
            }
        }
        if let Some(level_max) = self.level_max {
            if item.depth > level_max {
                return Ok(Select::Miss(item.into()));
            }
        }
        let replacements = self
            .matcher
            .match_replace_inlines(item.title)
            .map_err(|err| err.to_select_error("section"))?;
        item.title = replacements.item;
        if !replacements.matched_any {
            return Ok(Select::Miss(item.into()));
        }

        let selected = match self.part {
            SectionPart::Whole => item.into(),
            SectionPart::Heading => Paragraph { body: item.title }.into(),
            SectionPart::Body if item.body.is_empty() => return Ok(Select::Hit(Vec::new())),
            // Keep the blocks together so output separators only appear between matches.
            SectionPart::Body => MdElem::Doc(item.body),
        };
        Ok(Select::Hit(vec![selected]))
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::md_elem::inlines;
    use crate::select::{MatchReplace, SelectError};

    #[test]
    fn section_replacement_matches_on_title() {
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex("Some").replacement("Great")),
            level_min: None,
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["Some title, Some section!"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let replaced = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            replaced,
            Select::Hit(vec![MdElem::Section(Section {
                depth: 1,
                title: inlines!["Great title, Great section!"],
                body: vec![],
            })]),
        );
    }

    #[test]
    fn section_replacement_misses_on_title() {
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex("Unmatched").replacement("Great")),
            level_min: None,
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["Some title, Some section!"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let replaced = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            replaced,
            Select::Miss(MdElem::Section(Section {
                depth: 1,
                title: inlines!["Some title, Some section!"],
                body: vec![],
            })),
        );
    }

    #[test]
    fn section_replacement_invalid_on_title() {
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex("crosses boundary").replacement("Broken")),
            level_min: None,
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["crosses ", link["boundary"]("https://example.com")],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let replaced = section_selector.try_select(&MdContext::default(), section);

        assert_eq!(
            replaced,
            Err(SelectError::new(
                "regex replacement error in section selector: replacement crosses atomic boundary"
            ))
        );
    }

    #[test]
    fn section_regex_matches() {
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex("Great")),
            level_min: None,
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["Great title, Great section!"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let replaced = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            replaced,
            Select::Hit(vec![MdElem::Section(Section {
                depth: 1,
                title: inlines!["Great title, Great section!"],
                body: vec![],
            })]),
        );
    }

    #[test]
    fn section_regex_doesnt_match() {
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex("Awesome")),
            level_min: None,
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["Great title, Great section!"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let replaced = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            replaced,
            Select::Miss(MdElem::Section(Section {
                depth: 1,
                title: inlines!["Great title, Great section!"],
                body: vec![],
            })),
        );
    }

    #[test]
    fn section_with_min_matches() {
        // #{2,}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b),
            level_min: Some(2),
            level_max: None,
        };

        let section = Section {
            depth: 2,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Hit(vec![MdElem::Section(Section {
                depth: 2,
                title: inlines!["my title"],
                body: vec![],
            })]),
        );
    }

    #[test]
    fn section_with_min_misses() {
        // #{2,}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex(".*").replacement("X")),
            level_min: Some(2),
            level_max: None,
        };

        let section = Section {
            depth: 1,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Miss(MdElem::Section(Section {
                depth: 1,
                title: inlines!["my title"],
                body: vec![],
            })),
        );
    }

    #[test]
    fn section_with_max_matches() {
        // #{,2}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b),
            level_min: None,
            level_max: Some(2),
        };

        let section = Section {
            depth: 2,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Hit(vec![MdElem::Section(Section {
                depth: 2,
                title: inlines!["my title"],
                body: vec![],
            })]),
        );
    }

    #[test]
    fn section_with_max_misses() {
        // #{,2}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex(".*").replacement("X")),
            level_min: None,
            level_max: Some(2),
        };

        let section = Section {
            depth: 3,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Miss(MdElem::Section(Section {
                depth: 3,
                title: inlines!["my title"],
                body: vec![],
            })),
        );
    }

    #[test]
    fn section_exact_level_matches() {
        // #{2}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b),
            level_min: Some(2),
            level_max: Some(2),
        };

        let section = Section {
            depth: 2,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Hit(vec![MdElem::Section(Section {
                depth: 2,
                title: inlines!["my title"],
                body: vec![],
            })]),
        );
    }

    #[test]
    fn section_exact_level_misses() {
        // #{2}
        let section_matcher = SectionMatcher {
            part: SectionPart::Whole,
            title: MatchReplace::build(|b| b.match_regex(".*").replacement("X")),
            level_min: Some(2),
            level_max: Some(2),
        };

        let section = Section {
            depth: 1,
            title: inlines!["my title"],
            body: vec![],
        };

        let section_selector = SectionSelector::try_from(section_matcher).unwrap();
        let matched = section_selector.try_select(&MdContext::default(), section).unwrap();

        assert_eq!(
            matched,
            Select::Miss(MdElem::Section(Section {
                depth: 1,
                title: inlines!["my title"],
                body: vec![],
            })),
        );
    }
}
