use relaxng::source::Span;
use std::cell::RefCell;
use std::io::{self, Read, Seek, SeekFrom};
use std::ops::Range;

/// How much of a line to keep either side of the spans in it, in bytes.  More than is ever shown,
/// so that the renderer sees that there is more to the line, and marks it as cut.  Spans further
/// apart than this get separate windows.
const CONTEXT: u64 = 1000;

/// How many columns the spans that share a window may cover, so that all of them fit within
/// the renderer's width, with room for the marks that show where a line was cut.
const MAX_COLUMNS: usize = 128;

/// How much of a span is shown, in bytes.
const MAX_SPAN: u64 = 64 * 1024;

const CHUNK: u64 = 64 * 1024;
const CHECKPOINT_INTERVAL: u64 = 1024 * 1024;

/// The text of a file, of which only the parts around errors are held in memory.
pub struct SourceText<R> {
    name: String,
    state: RefCell<State<R>>,
}

struct State<R> {
    reader: R,
    /// Positions at intervals through the part of the file scanned so far, to look back from
    checkpoints: Vec<Position>,
    /// The last position found, which the next is usually after
    last: Position,
}

#[derive(Clone, Copy)]
struct Position {
    offset: u64,
    /// Counting from 1
    line: usize,
    line_start: u64,
    /// How many characters of the line are before this
    column: usize,
}

/// Lines of a [`SourceText`], which are cut if very long.
pub struct Window {
    pub text: String,
    /// Counting from 1
    pub first_line: usize,
    /// How many characters have been cut from the start of the first line
    pub cut_chars: usize,
    /// The index of each span in this window, and where it is in `text`
    pub spans: Vec<(usize, Range<usize>)>,
}

/// Spans near enough to each other to share a window.
struct Cluster {
    start: Position,
    end: Position,
    columns: Range<usize>,
    spans: Vec<(usize, Range<u64>)>,
}

impl<R: Read + Seek> SourceText<R> {
    pub fn new(name: impl Into<String>, reader: R) -> SourceText<R> {
        let start = Position {
            offset: 0,
            line: 1,
            line_start: 0,
            column: 0,
        };
        SourceText {
            name: name.into(),
            state: RefCell::new(State {
                reader,
                checkpoints: vec![start],
                last: start,
            }),
        }
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    /// The lines around `spans`, in the order that the spans are given.
    pub fn windows(&self, spans: &[Span]) -> io::Result<Vec<Window>> {
        let state = &mut *self.state.borrow_mut();
        let mut found = vec![];
        for (i, span) in spans.iter().enumerate() {
            let start = state.position(span.start)?;
            let end = state.position(span.end.clamp(start.offset, start.offset + MAX_SPAN))?;
            found.push(Cluster {
                start,
                end,
                columns: start.column.min(end.column)..start.column.max(end.column),
                spans: vec![(i, start.offset..end.offset)],
            });
        }
        found.sort_by_key(|c| c.start.offset);
        let mut clusters: Vec<Cluster> = vec![];
        for next in found {
            match clusters.last_mut() {
                Some(cluster) if cluster.is_near(&next) => cluster.merge(next),
                _ => clusters.push(next),
            }
        }
        clusters.sort_by_key(|c| c.spans.iter().map(|(i, _)| *i).min());
        clusters.into_iter().map(|c| state.window(c)).collect()
    }
}

impl<R: Read + Seek> State<R> {
    /// Finds the line and column at `offset`, or at the end of the file if that is sooner, as it
    /// may have changed since it was validated.
    fn position(&mut self, offset: u64) -> io::Result<Position> {
        // The first checkpoint is at 0, so there is always one at or before `offset`
        let i = self.checkpoints.partition_point(|p| p.offset <= offset) - 1;
        let mut pos = self.checkpoints[i];
        if (pos.offset..=offset).contains(&self.last.offset) {
            pos = self.last;
        }
        while pos.offset < offset {
            let bytes = self.read(pos.offset..offset.min(pos.offset + CHUNK))?;
            if bytes.is_empty() {
                break;
            }
            pos.advance(&bytes);
            let newest = self.checkpoints[self.checkpoints.len() - 1];
            if pos.offset >= newest.offset + CHECKPOINT_INTERVAL {
                self.checkpoints.push(pos);
            }
        }
        self.last = pos;
        Ok(pos)
    }

    fn window(&mut self, cluster: Cluster) -> io::Result<Window> {
        let Cluster { start, end, .. } = cluster;
        let mut offset = start.line_start.max(start.offset.saturating_sub(CONTEXT));
        let mut bytes = self.read(offset..end.offset + CONTEXT)?;
        let mut cut_chars = 0;
        if offset > start.line_start {
            let partial = bytes.iter().take_while(|b| !starts_char(**b)).count();
            bytes.drain(..partial);
            offset += partial as u64;
            cut_chars = start.column - count_chars(&bytes[..(start.offset - offset) as usize]);
        }
        let end = (end.offset - offset) as usize;
        if let Some(rest) = bytes[end..].iter().position(|b| *b == b'\n') {
            bytes.truncate(end + rest);
            if bytes.ends_with(b"\r") {
                bytes.pop();
            }
        }
        let text = offset_preserving_lossy(&bytes);
        let spans = cluster.spans.into_iter().map(|(i, span)| {
            // A span can end between the `\r` and `\n` that were removed
            let mut start = ((span.start - offset) as usize).min(text.len());
            let mut end = ((span.end - offset) as usize).min(text.len());
            while !text.is_char_boundary(start) {
                start -= 1;
            }
            while !text.is_char_boundary(end) {
                end += 1;
            }
            (i, start..end)
        });
        Ok(Window {
            spans: spans.collect(),
            first_line: start.line,
            cut_chars,
            text,
        })
    }

    /// Reads as much of `range` as there is.
    fn read(&mut self, range: Range<u64>) -> io::Result<Vec<u8>> {
        self.reader.seek(SeekFrom::Start(range.start))?;
        let mut bytes = vec![];
        let len = range.end - range.start;
        self.reader.by_ref().take(len).read_to_end(&mut bytes)?;
        Ok(bytes)
    }
}

impl Position {
    fn advance(&mut self, bytes: &[u8]) {
        let mut rest = bytes;
        if let Some(i) = bytes.iter().rposition(|b| *b == b'\n') {
            rest = &bytes[i + 1..];
            self.line += bytes.iter().filter(|b| **b == b'\n').count();
            self.line_start = self.offset + i as u64 + 1;
            self.column = 0;
        }
        self.column += count_chars(rest);
        self.offset += bytes.len() as u64;
    }
}

impl Cluster {
    /// Whether `next`, which starts no earlier, should share this window.
    fn is_near(&self, next: &Cluster) -> bool {
        next.start.offset < self.end.offset
            || (next.start.offset - self.end.offset <= CONTEXT
                && self.columns.end.max(next.columns.end)
                    - self.columns.start.min(next.columns.start)
                    <= MAX_COLUMNS)
    }

    fn merge(&mut self, next: Cluster) {
        if next.end.offset > self.end.offset {
            self.end = next.end;
        }
        self.columns =
            self.columns.start.min(next.columns.start)..self.columns.end.max(next.columns.end);
        self.spans.extend(next.spans);
    }
}

fn starts_char(byte: u8) -> bool {
    byte & 0xc0 != 0x80
}

fn count_chars(utf8: &[u8]) -> usize {
    utf8.iter().filter(|b| starts_char(**b)).count()
}

/// Converts `source` to a string for display, replacing each byte that is not part of valid UTF-8
/// with `?`. Unlike [`String::from_utf8_lossy`], whose replacement character is longer than the
/// byte it replaces, this keeps every byte offset the same, so that error spans still fall on
/// the text they were found in.
///
/// Characters that could disturb a terminal, but that annotate-snippets doesn't replace, are also
/// replaced with something of the same length.
fn offset_preserving_lossy(source: &[u8]) -> String {
    let mut text = String::with_capacity(source.len());
    for chunk in source.utf8_chunks() {
        // TODO: remove this once annotate-snippets replaces C1 controls, U+200E and U+200F
        //       https://github.com/rust-lang/annotate-snippets-rs/issues/521
        text.extend(chunk.valid().chars().map(|c| match c {
            '\u{80}'..='\u{9f}' => '\u{bf}',
            '\u{200e}' | '\u{200f}' => char::REPLACEMENT_CHARACTER,
            c => c,
        }));
        text.extend(std::iter::repeat_n('?', chunk.invalid().len()));
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Cursor;

    fn windows(text: &str, spans: &[(u64, u64)]) -> Vec<Window> {
        let spans: Vec<_> = spans.iter().map(|&(s, e)| Span::new(s, e)).collect();
        SourceText::new("f", Cursor::new(text))
            .windows(&spans)
            .unwrap()
    }

    #[track_caller]
    fn check(text: &str, spans: &[(u64, u64)], expected: (&str, usize, &[(usize, usize)])) {
        let windows = windows(text, spans);
        assert_eq!(windows.len(), 1);
        let w = &windows[0];
        let mut ranges = vec![(0, 0); spans.len()];
        for (i, r) in &w.spans {
            ranges[*i] = (r.start, r.end);
        }
        assert_eq!((&*w.text, w.first_line, &*ranges), expected);
        assert_eq!(w.cut_chars, 0);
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
    fn window_excludes_crlf_at_its_end() {
        let text = "ab\r\ncd\r\nef\r\n";
        check(text, &[(0, 1)], ("ab", 1, &[(0, 1)]));
        check(text, &[(4, 5), (8, 9)], ("cd\r\nef", 2, &[(0, 1), (4, 5)]));
        check(text, &[(6, 7)], ("cd", 2, &[(2, 2)]));
        check(text, &[(7, 7)], ("cd", 2, &[(2, 2)]));
        check("\r\n", &[(0, 1)], ("", 1, &[(0, 0)]));
    }

    #[test]
    fn window_fits_spans_to_the_text() {
        check("ab", &[(1, 9)], ("ab", 1, &[(1, 2)]));
        check("ab", &[(7, 9)], ("ab", 1, &[(2, 2)]));
        check("a\u{e9}b", &[(2, 2)], ("a\u{e9}b", 1, &[(1, 3)]));
    }

    #[test]
    fn window_cuts_a_long_line() {
        let text = format!("a\nx{}\nb", "\u{e9}".repeat(3000));
        let w = &windows(&text, &[(3003, 3005)])[0];
        assert_eq!((w.first_line, w.cut_chars), (2, 1001));
        assert_eq!(w.text.len(), 2002);
        assert_eq!(w.spans, [(0, 1000..1002)]);
    }

    #[test]
    fn distant_spans_get_separate_windows() {
        let text = format!("<a>\n{}</b>", "x\n".repeat(1_000_000));
        let end = text.len() as u64;
        let w = windows(&text, &[(end - 4, end), (0, 3)]);
        assert_eq!(w.len(), 2);
        assert_eq!((w[0].first_line, &*w[0].text), (1_000_002, "</b>"));
        assert_eq!((w[1].first_line, &*w[1].text), (1, "<a>"));
    }

    #[test]
    fn long_span_is_shortened() {
        let text = "x".repeat(1_000_000);
        let w = &windows(&text, &[(0, 1_000_000)])[0];
        assert_eq!(w.spans, [(0, 0..MAX_SPAN as usize)]);
    }

    #[test]
    fn positions_match_a_simple_count() {
        let text = "a\u{e9}\nb\n\n\u{4e00}cd".repeat(200_000);
        let mut state = SourceText::new("f", Cursor::new(&text)).state.into_inner();
        // Backwards as well as forwards
        for offset in [5, 2_300_000, 1_200_000, 1_200_001, 700_000, 0, 2_000_000] {
            let offset = (0..=offset).rfind(|&i| text.is_char_boundary(i)).unwrap();
            let before = &text[..offset];
            let line_start = before.rfind('\n').map_or(0, |i| i + 1);
            let p = state.position(offset as u64).unwrap();
            assert_eq!(p.line, before.matches('\n').count() + 1);
            assert_eq!(p.line_start, line_start as u64);
            assert_eq!(p.column, before[line_start..].chars().count());
        }
    }
}
