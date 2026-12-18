use std::ops::Range;

pub type Span = Range<usize>;

#[derive(Debug)]
pub enum DefineRule {
    // the name has been defined with '=' operator, and might have also been defined with '&=' or '|='
    AssignCombine(codemap::Span, Option<CombineRule>, Pattern),
    // the name has been defined with either '&=' or '|=', but has not yet been seen with '='
    CombineOnly(codemap::Span, CombineRule, Pattern),
}
impl DefineRule {
    pub fn pattern(&self) -> &Pattern {
        match self {
            DefineRule::AssignCombine(_, _, p) | DefineRule::CombineOnly(_, _, p) => p,
        }
    }

    pub fn span(&self) -> &codemap::Span {
        match self {
            DefineRule::AssignCombine(s, _, _) | DefineRule::CombineOnly(s, _, _) => s,
        }
    }
}
#[derive(Debug)]
pub enum CombineRule {
    Choice,
    Interleave,
}

#[derive(Debug)]
pub enum Pattern {
    Choice(Vec<Pattern>, codemap::Span),
    Interleave(Vec<Pattern>, codemap::Span),
    /// An ordered sequence of patterns
    Group(Vec<Pattern>, codemap::Span),
    Mixed(Box<Pattern>, codemap::Span),
    Empty(codemap::Span),
    Text(codemap::Span),
    NotAllowed(codemap::Span),
    Optional(Box<Pattern>, codemap::Span),
    ZeroOrMore(Box<Pattern>, codemap::Span),
    OneOrMore(Box<Pattern>, codemap::Span),
    Attribute(NameClass, Box<Pattern>, codemap::Span, Option<Annotation>),
    Element(NameClass, Box<Pattern>, codemap::Span, Option<Annotation>),
    Ref(codemap::Span, String, PatRef),
    DatatypeValue {
        datatype: crate::model::datatype::DatatypeValues,
        span: codemap::Span,
    },
    DatatypeName {
        datatype: crate::model::datatype::Datatypes,
        except: Option<Box<Pattern>>,
        span: codemap::Span,
    },
    List(Box<Pattern>, codemap::Span),
}

impl Pattern {
    /// The source location of this pattern.  For a pattern that merges several definitions
    /// combined with `|=` or `&=`, this is the location of one of those definitions.
    pub fn span(&self) -> codemap::Span {
        match self {
            Pattern::Choice(_, s)
            | Pattern::Interleave(_, s)
            | Pattern::Group(_, s)
            | Pattern::Mixed(_, s)
            | Pattern::Empty(s)
            | Pattern::Text(s)
            | Pattern::NotAllowed(s)
            | Pattern::Optional(_, s)
            | Pattern::ZeroOrMore(_, s)
            | Pattern::OneOrMore(_, s)
            | Pattern::Attribute(_, _, s, _)
            | Pattern::Element(_, _, s, _)
            | Pattern::Ref(s, _, _)
            | Pattern::List(_, s)
            | Pattern::DatatypeValue { span: s, .. }
            | Pattern::DatatypeName { span: s, .. } => *s,
        }
    }
}

/// Identifies a definition within a [`Model`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct PatRef(pub(crate) u32);

impl PatRef {
    pub fn index(self) -> usize {
        self.0 as usize
    }
}

/// A compiled schema: the definitions that [`Pattern::Ref`]s point into, and the start rule.
#[derive(Debug)]
pub struct Model {
    defines: Vec<Option<DefineRule>>,
    start: PatRef,
}

impl Model {
    pub(crate) fn new(defines: Vec<Option<DefineRule>>, start: PatRef) -> Model {
        Model { defines, start }
    }

    pub fn start(&self) -> PatRef {
        self.start
    }

    pub fn start_rule(&self) -> &DefineRule {
        &self[self.start]
    }

    /// The definition `r` names, or `None` for a slot that holds no definition.
    pub fn get(&self, r: PatRef) -> Option<&DefineRule> {
        self.defines.get(r.index()).and_then(Option::as_ref)
    }

    /// The number of definition slots; every `PatRef` in the model has a lower index.
    pub fn len(&self) -> usize {
        self.defines.len()
    }

    pub fn is_empty(&self) -> bool {
        self.defines.is_empty()
    }
}

impl std::ops::Index<PatRef> for Model {
    type Output = DefineRule;

    fn index(&self, r: PatRef) -> &DefineRule {
        self.get(r).expect("reference to an undefined definition")
    }
}

// TODO: will users want to know the prefix which was specified in the source file, prior to
//       resolution into the uri?
#[derive(Debug, PartialEq, Eq, Hash, Clone)]
pub enum NameClass {
    Named {
        namespace_uri: String,
        name: String,
    },
    NsName {
        namespace_uri: String,
        except: Option<Box<NameClass>>,
    },
    AnyName {
        except: Option<Box<NameClass>>,
    },
    Alt {
        a: Box<NameClass>,
        b: Box<NameClass>,
    },
}
impl NameClass {
    pub fn named(namespace_uri: String, name: String) -> NameClass {
        NameClass::Named {
            namespace_uri,
            name,
        }
    }
    pub fn ns_name(namespace_uri: String, except: Option<NameClass>) -> NameClass {
        NameClass::NsName {
            namespace_uri,
            except: except.map(Box::new),
        }
    }
    pub fn any_name(except: Option<NameClass>) -> NameClass {
        NameClass::AnyName {
            except: except.map(Box::new),
        }
    }
    pub fn alt(a: NameClass, b: NameClass) -> NameClass {
        NameClass::Alt {
            a: Box::new(a),
            b: Box::new(b),
        }
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone)]
pub struct Param {
    pub span: Span,
    pub name: String,
    pub value: String,
}

/// A fully-resolved annotation (namespace prefixes resolved to URIs)
#[derive(Debug)]
pub struct Annotation {
    pub documentation: Vec<AnnotationDocumentation>,
    pub attributes: Vec<AnnotationAttribute>,
    pub elements: Vec<AnnotationElement>,
}

#[derive(Debug)]
pub struct AnnotationDocumentation {
    pub content: String,
    pub span: Option<codemap::Span>,
}

#[derive(Debug)]
pub struct AnnotationAttribute {
    pub namespace_uri: String,
    pub local_name: String,
    pub value: String,
    pub span: Option<codemap::Span>,
}

#[derive(Debug)]
pub struct AnnotationElement {
    pub namespace_uri: String,
    pub local_name: String,
    pub attributes: Vec<AnnotationAttribute>,
    pub children: Vec<AnnotationContent>,
    pub span: Option<codemap::Span>,
}

#[derive(Debug)]
pub enum AnnotationContent {
    Element(AnnotationElement),
    Text(String),
}
