//! The query and filtering ability of mdq.
//!
//! The main item here is [`Selector`]:
//!
//! - Parse text into `Selector` using `try_into`.
//! - Run it against an [`MdDoc`](crate::md_elem::MdDoc) using [`Selector::find_nodes`].
//!
//! To build a selector without parsing a string, use the matcher structs'
//! `new` constructors. When destructuring a matcher, use `..` so code keeps
//! working if the matcher gains options in a later release.
//!
//! ```
//! use mdq::select::{MatchReplace, Matcher, SectionMatcher, Selector};
//!
//! let title = MatchReplace {
//!     matcher: Matcher::Any { explicit: true },
//!     replacement: None,
//! };
//! let section = SectionMatcher::new(title, Some(2), Some(2));
//! let SectionMatcher { level_min, .. } = section;
//! assert_eq!(level_min, Some(2));
//! let selector = Selector::Section(section);
//! assert_eq!(selector, Selector::try_from("#{2} *").unwrap());
//! ```
//! A struct literal can no longer create a selector matcher outside this crate:
//!
//! ```compile_fail,E0639
//! use mdq::select::{MatchReplace, Matcher, SectionMatcher};
//!
//! let title = MatchReplace {
//!     matcher: Matcher::Any { explicit: true },
//!     replacement: None,
//! };
//! let _ = SectionMatcher { title, level_min: None, level_max: None };
//! ```
mod api;
mod match_replace;
mod match_selector;
mod matcher;
mod sel_chain;
mod sel_code_block;
mod sel_link_like;
mod sel_list_item;
mod sel_section;
mod sel_single_matcher;
mod sel_table;
mod selector;
mod string_matcher;

pub(crate) use api::*;

pub use crate::query::ParseError;
pub use api::{Result, SelectError};
pub use match_replace::*;
pub use matcher::*;
pub use selector::*;
