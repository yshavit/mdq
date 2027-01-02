use crate::md_elem::{InvalidMd, ParseOptions};
use crate::output::{MdWriter, MdWriterOptions, SerializableMd};
use crate::query::{InnerParseError, ParseError};
use crate::run::cli::OutputFormat;
use crate::run::RunOptions;
use crate::select::{SelectError, Selector};
use crate::{md_elem, output, query};
use pest::Span;
use std::fmt::{Display, Formatter};
use std::io;
use std::io::Write;

/// The run's overall possible error.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// User provided an invalid selector string.
    ///
    /// This comes from [`Selector`'s `TryFrom::<&str>`][Selector#impl-TryFrom<%26str>-for-Selector].
    QueryParse(QueryParseError),

    /// The Markdown file failed to parse.
    ///
    /// This comes from [`md_elem::MdDoc::parse`]..
    MarkdownParse(InvalidMd),

    /// Couldn't read an input file.
    FileReadError(Input, io::Error),

    /// An error occurred during selection processing.
    SelectionError(SelectError),

    /// Couldn't write output.
    OutputWriteError(io::Error),
}

impl std::error::Error for Error {}

/// Returned when the selector string is not valid.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct QueryParseError {
    query_string: String,
    error: ParseError,
}

impl std::error::Error for QueryParseError {}

impl Display for QueryParseError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match &self.error.inner {
            InnerParseError::Pest(err) => {
                write!(f, "{err}")
            }
            InnerParseError::Other(span, message) => {
                let Some(full_span) = Span::new(&self.query_string, span.start, span.end) else {
                    // not expected to happen, but just in case!
                    return write!(
                        f,
                        "parse error at byte {} of {:?}: {}",
                        span.start, self.query_string, message
                    );
                };
                let pest_err = query::Error::new_from_span(full_span, message.to_string());
                write!(f, "{pest_err}")
            }
        }
    }
}

/// Stdin or an input file by path.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Input {
    Stdin,
    FilePath(String),
}

impl Error {
    pub(crate) fn from_io_error(error: io::Error, file: Input) -> Self {
        Error::FileReadError(file, error)
    }
}

impl Display for Input {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Input::Stdin => f.write_str("stdin"),
            Input::FilePath(file) => write!(f, "file {file:?}"),
        }
    }
}

impl Display for Error {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::QueryParse(err) => {
                writeln!(f, "Syntax error in select specifier:")?;
                writeln!(f, "{err}")
            }
            Error::MarkdownParse(err) => {
                writeln!(f, "Markdown parse error:")?;
                writeln!(f, "{err}")
            }
            Error::FileReadError(file, err) => {
                #[cfg(test)]
                {
                    // For tests, use a simpler, more portable error string. Especially useful for integ tests.
                    writeln!(f, "{err} while reading {file}")?
                }
                #[cfg(not(test))]
                {
                    writeln!(f, "{} while reading {file}", err.kind())?
                }
                Ok(())
            }
            Error::SelectionError(err) => {
                writeln!(f, "Selection error:")?;
                writeln!(f, "{err}")
            }
            Error::OutputWriteError(err) => {
                #[cfg(test)]
                {
                    writeln!(f, "{err} while writing output")?
                }
                #[cfg(not(test))]
                {
                    writeln!(f, "{} while writing output", err.kind())?
                }
                Ok(())
            }
        }
    }
}

/// A simple facade for handling I/O.
///
/// This trait lets you do "I/O-y stuff" like mocking out stdin or reading files. The [`run`] method uses it.
pub trait OsFacade {
    /// Read stdin (or your mock of it) to a `String`.
    fn read_stdin(&self) -> io::Result<String>;

    /// Read a file path (or your mock of one) to a `String`.
    fn read_file(&self, path: &str) -> io::Result<String>;

    /// Get a writer for stdout (or your mock of it).
    fn stdout(&mut self) -> impl Write;

    /// Handle an error.
    fn write_error(&mut self, err: Error);

    /// Read a slice of file paths into a single, concatenated `String`.
    ///
    /// The default implementation (which you should feel free to use) treats the file path `"-"` as stdin. The first
    /// `"-"` reads all of stdin (via [`Self::read_stdin`]), and subsequent `"-"`s get silently ignored.
    fn read_all(&self, markdown_file_paths: &[String]) -> Result<String, Error> {
        if markdown_file_paths.is_empty() {
            return self.read_stdin().map_err(|err| Error::from_io_error(err, Input::Stdin));
        }
        let mut contents = String::new();
        let mut have_read_stdin = false;
        for path in markdown_file_paths {
            if path == "-" {
                if !have_read_stdin {
                    contents.push_str(
                        &self
                            .read_stdin()
                            .map_err(|err| Error::from_io_error(err, Input::Stdin))?,
                    );
                    have_read_stdin = true
                }
            } else {
                let path_contents = self
                    .read_file(path)
                    .map_err(|err| Error::from_io_error(err, Input::FilePath(path.to_string())))?;
                contents.push_str(&path_contents);
            }
            contents.push('\n');
        }
        Ok(contents)
    }
}

/// Runs mdq end to end.
///
/// This uses the provided [RunOptions] and [OsFacade] to read files into [`md_elem::MdElem`], filters them via the selector
/// string in [`RunOptions::selectors`], and then writes them to the given [`OsFacade`] in the format specified by
/// [`RunOptions::output`].
pub fn run(cli: &RunOptions, os: &mut impl OsFacade) -> bool {
    match run_or_error(cli, os) {
        Ok(ok) => ok,
        Err(err) => {
            os.write_error(err);
            false
        }
    }
}

fn run_or_error(cli: &RunOptions, os: &mut impl OsFacade) -> Result<bool, Error> {
    let contents_str = os.read_all(&cli.markdown_file_paths)?;
    let options = ParseOptions::default();
    let options = ParseOptions {
        allow_unknown_markdown: cli.allow_unknown_markdown,
        max_nesting_depth: cli.max_nesting_depth.unwrap_or(options.max_nesting_depth),
        ..options
    };
    let md_doc = md_elem::MdDoc::parse(&contents_str, &options).map_err(Error::MarkdownParse)?;

    let selectors_str = &cli.selectors;
    let selectors: Selector = match selectors_str.try_into() {
        Ok(selectors) => selectors,
        Err(error) => {
            return Err(Error::QueryParse(QueryParseError {
                query_string: selectors_str.to_string(),
                error,
            }));
        }
    };

    let (pipeline_nodes, ctx) = selectors.find_nodes(md_doc).map_err(Error::SelectionError)?;

    let md_options: MdWriterOptions = cli.into();

    let found_any = !pipeline_nodes.is_empty();

    if !cli.quiet {
        let mut stdout = os.stdout();
        match cli.output {
            OutputFormat::Markdown | OutputFormat::Md => {
                MdWriter::with_options(md_options).write(&ctx, &pipeline_nodes, &mut output::IoAdapter(&mut stdout));
            }
            OutputFormat::Json => {
                let inline_options = md_options.inline_options;
                match serde_json::to_writer(&mut stdout, &SerializableMd::new(&pipeline_nodes, &ctx, inline_options)) {
                    Ok(()) => {}
                    Err(err) if err.io_error_kind() == Some(io::ErrorKind::BrokenPipe) => {}
                    Err(err) => return Err(Error::OutputWriteError(err.into())),
                }
            }
            OutputFormat::Plain => {
                output::PlainWriter::with_options(output::PlainWriterOptions {
                    include_breaks: cli.should_add_breaks(),
                })
                .write(&pipeline_nodes, &mut stdout);
            }
        }
    }

    Ok(found_any)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::ErrorKind;

    struct FailingWriter {
        kind: ErrorKind,
    }

    impl Write for FailingWriter {
        fn write(&mut self, _buf: &[u8]) -> io::Result<usize> {
            Err(io::Error::new(self.kind, "boom"))
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    struct MockOs {
        stdin: &'static str,
        error_kind: ErrorKind,
        errors: Vec<Error>,
    }

    impl OsFacade for MockOs {
        fn read_stdin(&self) -> io::Result<String> {
            Ok(self.stdin.to_string())
        }

        fn read_file(&self, path: &str) -> io::Result<String> {
            Err(io::Error::new(ErrorKind::NotFound, path))
        }

        fn stdout(&mut self) -> impl Write {
            FailingWriter { kind: self.error_kind }
        }

        fn write_error(&mut self, err: Error) {
            self.errors.push(err);
        }
    }

    fn json_options(selectors: &str) -> RunOptions {
        RunOptions {
            selectors: selectors.to_string(),
            output: OutputFormat::Json,
            ..RunOptions::default()
        }
    }

    #[test]
    fn json_output_broken_pipe_is_ignored() {
        let mut os = MockOs {
            stdin: "- item\n",
            error_kind: ErrorKind::BrokenPipe,
            errors: Vec::new(),
        };

        let found_any = run(&json_options("-"), &mut os);

        assert!(found_any);
        assert!(os.errors.is_empty());
    }

    #[test]
    fn json_output_broken_pipe_preserves_not_found_return() {
        let mut os = MockOs {
            stdin: "- item\n",
            error_kind: ErrorKind::BrokenPipe,
            errors: Vec::new(),
        };

        let found_any = run(&json_options("# missing"), &mut os);

        assert!(!found_any);
        assert!(os.errors.is_empty());
    }

    #[test]
    fn json_output_other_io_error_is_reported() {
        let mut os = MockOs {
            stdin: "- item\n",
            error_kind: ErrorKind::PermissionDenied,
            errors: Vec::new(),
        };

        let found_any = run(&json_options("-"), &mut os);

        assert!(!found_any);
        assert_eq!(os.errors.len(), 1);
        assert!(matches!(
            &os.errors[0],
            Error::OutputWriteError(err) if err.kind() == ErrorKind::PermissionDenied
        ));
    }
}
