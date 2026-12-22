//! URI references with the syntax of RFC 2396 as amended by RFC 2732, which is what XSD 1.0
//! section 3.2.17.1 requires of an anyURI once XLink escaping has been applied.  XSD 1.1 changes
//! the definition of anyURI, but relaxng is still defined in terms of XSD 1.0.

// Looking at altnatives,  `uriparse`, `fluent-uri`, `iri-string` and
// `oxiri` crates follow RFC 3986 or RFC 3987, and `url` follows the WHATWG URL Standard.  RFC 3986
// differs from RFC 2396 by allowing `[` and `]` only around an IP
// literal, so it rejects links such as `page#![tab]`, and it accepts `foo:`.  The only RFC 2396
// crate, `rfc2396`, lacks the RFC 2732 amendment, so it rejects brackets, including IPv6
// literals.

// TODO: consider delivering better diagnostics on parse failure, and exposing
//       these during document validation

/// A string that matches the `URI-reference` production of RFC 2396, as amended by RFC 2732.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Rfc2396UriRef<'a>(&'a str);

impl<'a> Rfc2396UriRef<'a> {
    pub(crate) fn parse(s: &'a str) -> Option<Self> {
        uri_reference(s.as_bytes()).then_some(Self(s))
    }
}

impl AsRef<str> for Rfc2396UriRef<'_> {
    fn as_ref(&self) -> &str {
        self.0
    }
}

fn is_unreserved(b: u8) -> bool {
    b.is_ascii_alphanumeric() || b"-_.!~*'()".contains(&b)
}

fn is_uric(b: u8) -> bool {
    is_unreserved(b) || b";/?:@&=+$,[]".contains(&b)
}

fn is_path_char(b: u8) -> bool {
    is_unreserved(b) || b":@&=+$,;/".contains(&b)
}

fn is_rel_segment_char(b: u8) -> bool {
    is_unreserved(b) || b";@&=+$,".contains(&b)
}

fn is_reg_name_char(b: u8) -> bool {
    is_unreserved(b) || b"$,;:@&=+".contains(&b)
}

fn is_userinfo_char(b: u8) -> bool {
    is_unreserved(b) || b";:&=+$,".contains(&b)
}

fn is_scheme_char(b: u8) -> bool {
    b.is_ascii_alphanumeric() || b"+-.".contains(&b)
}

/// Every byte is allowed or is part of a `%` HEX HEX escape.
fn escaped_run(s: &[u8], allowed: fn(u8) -> bool) -> bool {
    let mut i = 0;
    while i < s.len() {
        if s[i] == b'%' {
            if !(s.get(i + 1).is_some_and(u8::is_ascii_hexdigit)
                && s.get(i + 2).is_some_and(u8::is_ascii_hexdigit))
            {
                return false;
            }
            i += 3;
        } else if allowed(s[i]) {
            i += 1;
        } else {
            return false;
        }
    }
    true
}

fn split_at_first(s: &[u8], delim: u8) -> (&[u8], Option<&[u8]>) {
    match s.iter().position(|&b| b == delim) {
        Some(i) => (&s[..i], Some(&s[i + 1..])),
        None => (s, None),
    }
}

fn uri_reference(s: &[u8]) -> bool {
    let (s, fragment) = split_at_first(s, b'#');
    if fragment.is_some_and(|f| !escaped_run(f, is_uric)) {
        return false;
    }
    if s.is_empty() {
        return true;
    }
    match scheme_len(s) {
        Some(n) => absolute_uri(&s[n + 1..]),
        None => path_and_query(s, true),
    }
}

fn scheme_len(s: &[u8]) -> Option<usize> {
    if !s.first()?.is_ascii_alphabetic() {
        return None;
    }
    let n = s.iter().position(|&b| !is_scheme_char(b))?;
    (s[n] == b':').then_some(n)
}

fn absolute_uri(rest: &[u8]) -> bool {
    match rest.first() {
        None => false,
        Some(b'/') => path_and_query(rest, false),
        // RFC 2732 added '[' and ']' to uric but not to uric_no_slash, which RFC 2396 lists
        // as uric without '/'.  We diverge from the letter of the spec and take that omission
        // as an error, as java.net.URI and Xerces do, so an opaque part may start with either.
        Some(_) => escaped_run(rest, is_uric),
    }
}

/// `relativeURI` when `relative`, otherwise `hier_part`.
fn path_and_query(s: &[u8], relative: bool) -> bool {
    let (path, query) = split_at_first(s, b'?');
    if query.is_some_and(|q| !escaped_run(q, is_uric)) {
        return false;
    }
    if let Some(after) = path.strip_prefix(b"//") {
        let end = after.iter().position(|&b| b == b'/').unwrap_or(after.len());
        authority(&after[..end]) && escaped_run(&after[end..], is_path_char)
    } else if path.first() == Some(&b'/') {
        escaped_run(path, is_path_char)
    } else if relative {
        // RFC 2396's relativeURI needs a path, yet its section 5.2 step 2 and its Appendix C.1
        // example "?y" expect a reference that is only a query.  The verifier's note on RFC
        // erratum 452 confirms that example is correct, and RFC 3986 corrected the grammar to
        // allow such references.  We diverge from the letter of the spec, as java.net.URI (Jing)
        // and Xerces do.
        let end = path.iter().position(|&b| b == b'/').unwrap_or(path.len());
        (end > 0 || path.is_empty())
            && escaped_run(&path[..end], is_rel_segment_char)
            && escaped_run(&path[end..], is_path_char)
    } else {
        false
    }
}

fn authority(a: &[u8]) -> bool {
    (!a.is_empty() && escaped_run(a, is_reg_name_char)) || server(a)
}

fn server(a: &[u8]) -> bool {
    if a.is_empty() {
        return true;
    }
    let (userinfo, hostport) = match a.iter().position(|&b| b == b'@') {
        Some(i) => (&a[..i], &a[i + 1..]),
        None => (&a[..0], a),
    };
    if !escaped_run(userinfo, is_userinfo_char) {
        return false;
    }
    let (host_ok, port) = if let Some(rest) = hostport.strip_prefix(b"[") {
        match rest.iter().position(|&b| b == b']') {
            Some(i) => (ipv6_address(&rest[..i]), &rest[i + 1..]),
            None => return false,
        }
    } else {
        let end = hostport
            .iter()
            .position(|&b| b == b':')
            .unwrap_or(hostport.len());
        let host = &hostport[..end];
        (hostname(host) || ipv4_address(host), &hostport[end..])
    };
    host_ok
        && match port.split_first() {
            None => true,
            Some((b':', digits)) => digits.iter().all(u8::is_ascii_digit),
            Some(_) => false,
        }
}

fn hostname(h: &[u8]) -> bool {
    let h = h.strip_suffix(b".").unwrap_or(h);
    let mut labels = h.split(|&b| b == b'.').peekable();
    while let Some(label) = labels.next() {
        let (Some(first), Some(last)) = (label.first(), label.last()) else {
            return false;
        };
        let first_ok = if labels.peek().is_none() {
            first.is_ascii_alphabetic()
        } else {
            first.is_ascii_alphanumeric()
        };
        if !first_ok
            || !last.is_ascii_alphanumeric()
            || !label
                .iter()
                .all(|&b| b.is_ascii_alphanumeric() || b == b'-')
        {
            return false;
        }
    }
    true
}

/// RFC 2732 replaces RFC 2396's `IPv4address` with RFC 2373's, which allows at most three
/// digits in each part.
fn ipv4_address(h: &[u8]) -> bool {
    let mut parts = 0;
    for part in h.split(|&b| b == b'.') {
        if !(1..=3).contains(&part.len()) || !part.iter().all(u8::is_ascii_digit) {
            return false;
        }
        parts += 1;
    }
    parts == 4
}

/// RFC 2373 section 2.2: eight 16-bit pieces, the last two of which may be written as an IPv4
/// address, and one `::` that stands for at least one zero piece.  The ABNF in its Appendix B
/// neither limits the count nor allows `::` directly before an IPv4 address, though the examples
/// in section 2.2 do, so this follows the prose.
fn ipv6_address(s: &[u8]) -> bool {
    let (hex, v4_pieces) = if s.contains(&b'.') {
        let Some(i) = s.iter().rposition(|&b| b == b':') else {
            return false;
        };
        if !ipv4_address(&s[i + 1..]) {
            return false;
        }
        let hex = if i > 0 && s[i - 1] == b':' {
            &s[..=i]
        } else {
            &s[..i]
        };
        (hex, 2)
    } else {
        (s, 0)
    };
    let compressed = hex.windows(2).position(|w| w == b"::");
    let pieces = match compressed {
        Some(i) => {
            let (left, right) = (&hex[..i], &hex[i + 2..]);
            match (hex_seq(left, true), hex_seq(right, true)) {
                (Some(l), Some(r)) => l + r,
                _ => return false,
            }
        }
        None => match hex_seq(hex, false) {
            Some(n) => n,
            None => return false,
        },
    };
    let total = pieces + v4_pieces;
    if compressed.is_some() {
        total <= 7
    } else {
        total == 8
    }
}

fn hex_seq(s: &[u8], may_be_empty: bool) -> Option<usize> {
    if s.is_empty() {
        return may_be_empty.then_some(0);
    }
    let mut n = 0;
    for piece in s.split(|&b| b == b':') {
        if !(1..=4).contains(&piece.len()) || !piece.iter().all(u8::is_ascii_hexdigit) {
            return None;
        }
        n += 1;
    }
    Some(n)
}

#[cfg(test)]
mod test {
    use super::Rfc2396UriRef;

    #[test]
    fn accepts() {
        for s in [
            "",
            "#",
            "#frag",
            "#[x]",
            "http://example.com/x",
            "http://example.com",
            "http://example.com:",
            "http://example.com:8080/a?b#c",
            "http://x:65536/",
            "http://user:pw@example.com/",
            "http://example.com./",
            "http://a-b.c0m/",
            "http://1.2.3.4/",
            "http://[::1]/",
            "http://[::]/",
            "http://[1:2:3:4:5:6:7:8]:80/",
            "http://[1:2:3:4:5:6:7::]/",
            "http://[::1.2.3.4]/",
            "http://[::ffff:1.2.3.4]/",
            "http://[1:2:3:4:5:6:1.2.3.4]/",
            "http://[::1]/?q=[]",
            "https://example.org/page?q=a%20b&lang=en#![tab]section/path",
            "http://h/a;p=1/b;q",
            "http://-bad-host-is-a-reg_name/",
            "http://a@b@c:1:2/",
            "a:b:c/d:e#[",
            "file:///etc/passwd",
            "//",
            "//host",
            "foo://",
            "mailto:a@b",
            "urn:isbn:0451450523",
            "mailto:x[y]",
            "a+b.c-d:x",
            "p",
            "p/q:r",
            "./a:b",
            "/",
            "/a//b",
            "/a:b",
            "p?q=[x]",
            "p?x=[",
            "p?a?b",
            "p/:#]",
            "%41",
            "a%2fb",
            // Brackets first in an opaque part, against the letter of RFC 2732 (see absolute_uri)
            "mailto:[x]",
            "mailto:]",
            // A query with no path, against the letter of RFC 2396 (see path_and_query)
            "?",
            "?q",
            "?q=[x]",
            "?x#[]",
        ] {
            assert!(Rfc2396UriRef::parse(s).is_some(), "must accept {s:?}");
        }
    }

    #[test]
    fn rejects() {
        for s in [
            "100%",
            "%zz",
            "%4",
            "a#b#c",
            "1abc:foo",
            ":foo",
            "foo:",
            "foo:#ok",
            "foo:#[]",
            "a b",
            "<x>",
            "a|b",
            "a{b}",
            "http://[",
            "http://[::1",
            "http://[::1]x/",
            "http://[::1]:8a/",
            "http://h/a[b]",
            "p?q=%a[",
            "p#[]#x",
            "1abc:foo#[]",
            "http://[1:2:3:4:5:6:7]/",
            "http://[1:2:3:4:5:6:7:8:9]/",
            "http://[1:2:3:4:5:6:7:8::]/",
            "http://[1::2::3]/",
            "http://[:::]/",
            "http://[12345::]/",
            "http://[g::]/",
            "http://[::1.2.3]/",
            "http://[::1.2.3.1000]/",
            "http://[1:2:3:4:5:6:7:1.2.3.4]/",
            "http://[v1.x]/",
            // java.net.URI (and so Jing) accepts these; but RFC 2396 as amended by RFC 2732 does
            // not. We follow the spec.
            "ünïcode",
            "http://[::1%25eth0]/",
            "http://[::1.2.3.0144]/",
        ] {
            assert!(Rfc2396UriRef::parse(s).is_none(), "must reject {s:?}");
        }
    }
}
