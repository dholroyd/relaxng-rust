//! Locations in the source text of schemas and documents.

use std::ops::Range;
use std::sync::Arc;

/// A range of byte offsets within a single file.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Span {
    pub start: u64,
    /// Exclusive
    pub end: u64,
}

impl Span {
    pub fn new(start: u64, end: u64) -> Span {
        Span { start, end }
    }

    /// The range to index the text with, as in `&text[span.range()]`.
    ///
    /// # Panics
    ///
    /// If the offsets don't fit in a `usize`.
    pub fn range(self) -> Range<usize> {
        let offset = |n: u64| usize::try_from(n).expect("offset doesn't fit in usize");
        offset(self.start)..offset(self.end)
    }
}

impl From<Range<u64>> for Span {
    fn from(range: Range<u64>) -> Span {
        Span::new(range.start, range.end)
    }
}

impl From<Range<usize>> for Span {
    fn from(range: Range<usize>) -> Span {
        Span::new(range.start as u64, range.end as u64)
    }
}

impl From<Span> for Range<u64> {
    fn from(span: Span) -> Range<u64> {
        span.start..span.end
    }
}

/// A location in one of the files of a schema, which [`Sources::locate`] finds.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct SourceSpan {
    // Offsets into all of the schema's files, as though they were joined together.  There are
    // spans throughout the model, so their size matters.
    start: u32,
    end: u32,
}

/// The name and text of a schema file.
#[derive(Debug)]
pub struct SourceFile {
    start: u32,
    name: String,
    text: String,
}

impl SourceFile {
    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn text(&self) -> &str {
        &self.text
    }

    /// The span of the whole file.
    pub fn span(&self) -> SourceSpan {
        self.subspan(0..self.text.len())
    }

    pub(crate) fn subspan(&self, range: Range<usize>) -> SourceSpan {
        assert!(range.start <= range.end && range.end <= self.text.len());
        // These fit, as `Sources::add` checked that the end of the file does
        SourceSpan {
            start: self.start + range.start as u32,
            end: self.start + range.end as u32,
        }
    }
}

/// The files that make up a schema, which its [`SourceSpan`]s refer to.
#[derive(Debug, Default)]
pub struct Sources {
    files: Vec<Arc<SourceFile>>,
    next_start: u32,
}

impl Sources {
    /// Returns `None` if there would be too much text in total for a [`SourceSpan`] to refer to.
    pub(crate) fn add(&mut self, name: String, text: String) -> Option<Arc<SourceFile>> {
        let start = self.next_start;
        let end = start.checked_add(u32::try_from(text.len()).ok()?)?;
        // The gap tells the end of one file from the start of the next
        self.next_start = end.checked_add(1)?;
        let file = Arc::new(SourceFile { start, name, text });
        self.files.push(file.clone());
        Some(file)
    }

    /// All of the files, in the order they were loaded.
    pub fn files(&self) -> impl Iterator<Item = &SourceFile> {
        self.files.iter().map(|f| &**f)
    }

    /// The file that `span` is in, and where it is in that file.
    ///
    /// # Panics
    ///
    /// May panic if `span` did not come from the same schema as these sources.
    pub fn locate(&self, span: SourceSpan) -> (&SourceFile, Span) {
        let next = self.files.partition_point(|f| f.start <= span.start);
        let file = &self.files[next - 1];
        let offset = |n: u32| u64::from(n - file.start);
        (file, Span::new(offset(span.start), offset(span.end)))
    }

    /// The source text that `span` covers.
    ///
    /// # Panics
    ///
    /// May panic if `span` did not come from the same schema as these sources.
    pub fn text(&self, span: SourceSpan) -> &str {
        let (file, span) = self.locate(span);
        &file.text[span.range()]
    }
}

#[cfg(test)]
impl SourceSpan {
    pub(crate) fn dummy() -> SourceSpan {
        Sources::default()
            .add("test".into(), String::new())
            .unwrap()
            .span()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn spans_are_located_in_their_file() {
        let mut sources = Sources::default();
        for (name, text) in [("a", "abc"), ("empty", ""), ("b", "de")] {
            sources.add(name.into(), text.into()).unwrap();
        }
        let locate = |span| {
            let (file, span) = sources.locate(span);
            (file.name(), span.start, span.end)
        };
        let files: Vec<_> = sources.files().collect();
        assert_eq!(locate(files[0].span()), ("a", 0, 3));
        assert_eq!(locate(files[0].subspan(3..3)), ("a", 3, 3));
        assert_eq!(locate(files[1].span()), ("empty", 0, 0));
        assert_eq!(locate(files[2].subspan(0..0)), ("b", 0, 0));
        assert_eq!(locate(files[2].subspan(1..2)), ("b", 1, 2));
        assert_eq!(sources.text(files[2].subspan(1..2)), "e");
    }

    #[test]
    fn too_much_text_is_refused() {
        let mut sources = Sources {
            files: vec![],
            next_start: u32::MAX - 3,
        };
        assert!(sources.add("a".into(), "abcd".into()).is_none());
        let file = sources.add("b".into(), "ab".into()).unwrap();
        assert_eq!(sources.text(file.span()), "ab");
        assert!(sources.add("c".into(), "a".into()).is_none());
    }
}
