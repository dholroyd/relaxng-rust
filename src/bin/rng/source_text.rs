use relaxng::source::Span;
use std::borrow::Cow;
use std::ops::Range;

/// The text of a file, indexed so that the lines around an error can be found without scanning
/// the whole of it for each error.
pub struct SourceText<'a> {
    name: Cow<'a, str>,
    text: Cow<'a, str>,
    /// The offset at which each line starts
    line_starts: Vec<usize>,
}

/// How much of a long line to keep either side of the spans in it, in bytes.  More than is ever
/// shown, so that the renderer sees that there is more to the line, and marks it as cut.
const CONTEXT: usize = 1000;

/// Lines of a [`SourceText`], which are whole unless there is only one and it is very long.
pub struct Window<'a> {
    pub text: &'a str,
    /// Counting from 1
    pub first_line: usize,
    /// How many characters have been cut from the start of the line
    pub cut_chars: usize,
    /// The spans that the window was made for, relative to its start
    pub ranges: Vec<Range<usize>>,
}

impl<'a> SourceText<'a> {
    pub fn new(name: impl Into<Cow<'a, str>>, text: impl Into<Cow<'a, str>>) -> SourceText<'a> {
        let text = text.into();
        let line_starts = std::iter::once(0)
            .chain(text.match_indices('\n').map(|(i, _)| i + 1))
            .collect();
        SourceText {
            name: name.into(),
            text,
            line_starts,
        }
    }

    pub fn from_bytes(name: impl Into<Cow<'a, str>>, source: &[u8]) -> SourceText<'a> {
        SourceText::new(name, offset_preserving_lossy(source))
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    /// The lines from the first that `spans` touch to the last.
    pub fn window(&self, spans: impl Iterator<Item = Span>) -> Window<'_> {
        let mut ranges: Vec<_> = spans.map(|span| self.clamp(span)).collect();
        let start = ranges.iter().map(|r| r.start).min().unwrap_or(0);
        let end = ranges.iter().map(|r| r.end).max().unwrap_or(0);
        // The first line starts at 0, so at least one line starts at or before any offset
        let first_line = self.line_starts.partition_point(|&s| s <= start);
        let mut window_start = self.line_starts[first_line - 1];
        let next_line = self.line_starts.partition_point(|&s| s <= end);
        let mut window_end = match self.line_starts.get(next_line) {
            Some(next) => next - 1,
            None => self.text.len(),
        };
        let mut cut_chars = 0;
        if next_line == first_line {
            let line_start = window_start;
            window_start = self.floor_char(start.saturating_sub(CONTEXT).max(line_start));
            window_end = self.ceil_char((end + CONTEXT).min(window_end));
            cut_chars = self.text[line_start..window_start].chars().count();
        }
        for r in &mut ranges {
            *r = r.start - window_start..r.end - window_start;
        }
        Window {
            text: &self.text[window_start..window_end],
            first_line,
            cut_chars,
            ranges,
        }
    }

    /// Fits `span` to the text, which may have changed since it was validated, without splitting
    /// any character.
    fn clamp(&self, span: Span) -> Range<usize> {
        let offset =
            |n: u64| usize::try_from(n).map_or(self.text.len(), |n| n.min(self.text.len()));
        let end = offset(span.end);
        let start = offset(span.start).min(end);
        self.floor_char(start)..self.ceil_char(end)
    }

    fn floor_char(&self, mut offset: usize) -> usize {
        while !self.text.is_char_boundary(offset) {
            offset -= 1;
        }
        offset
    }

    fn ceil_char(&self, mut offset: usize) -> usize {
        while !self.text.is_char_boundary(offset) {
            offset += 1;
        }
        offset
    }
}

/// Converts `source` to a string for display, replacing each byte that is not part of valid UTF-8
/// with `?`. Unlike [`String::from_utf8_lossy`], whose replacement character is longer than the
/// byte it replaces, this keeps every byte offset the same, so that error spans still fall on
/// the text they were found in.
fn offset_preserving_lossy(source: &[u8]) -> String {
    let mut text = String::with_capacity(source.len());
    for chunk in source.utf8_chunks() {
        text.push_str(chunk.valid());
        text.extend(std::iter::repeat_n('?', chunk.invalid().len()));
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    #[track_caller]
    fn check(text: &str, spans: &[(u64, u64)], expected: (&str, usize, &[(usize, usize)])) {
        let source = SourceText::new("f", text);
        let w = source.window(spans.iter().map(|&(start, end)| Span::new(start, end)));
        let ranges: Vec<_> = w.ranges.iter().map(|r| (r.start, r.end)).collect();
        assert_eq!((w.text, w.first_line, &*ranges), expected);
    }

    #[test]
    fn window_covers_whole_lines() {
        let text = "ab\ncd\nef\n";
        check(text, &[(0, 1)], ("ab", 1, &[(0, 1)]));
        check(text, &[(4, 5)], ("cd", 2, &[(1, 2)]));
        check(text, &[(6, 7), (4, 5)], ("cd\nef", 2, &[(3, 4), (1, 2)]));
        // At the end of a line, and of the text
        check(text, &[(5, 5)], ("cd", 2, &[(2, 2)]));
        check(text, &[(9, 9)], ("", 4, &[(0, 0)]));
        check("", &[(0, 0)], ("", 1, &[(0, 0)]));
    }

    #[test]
    fn window_fits_spans_to_the_text() {
        check("ab", &[(1, 9)], ("ab", 1, &[(1, 2)]));
        check("ab", &[(7, 9)], ("ab", 1, &[(2, 2)]));
        check("a\u{e9}b", &[(2, 2)], ("a\u{e9}b", 1, &[(1, 3)]));
    }

    #[test]
    fn window_cuts_a_long_line() {
        let line = "\u{e9}".repeat(3000);
        let text = format!("a\n{line}\nb");
        let source = SourceText::new("f", text.as_str());
        let w = source.window([Span::new(3002, 3004)].into_iter());
        assert_eq!((w.first_line, w.cut_chars), (2, 1000));
        assert_eq!(w.text.len(), 2 * CONTEXT + 2);
        assert_eq!(w.ranges[0], 1000..1002);
    }
}
