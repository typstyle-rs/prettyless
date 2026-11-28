//! # prettyless (a fork of pretty.rs)
//!
//! Original work Copyright (c) 2014 Jonathan Sterling and Darin Morrison
//! Modifications Copyright (c) 2025 QuadnucYard
//!
//! This crate defines a
//! [Wadler-style](http://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf)
//! pretty-printing API.
//!
//! Start with the static functions of [Doc](enum.Doc.html).
//!
//! ## Quick start
//!
//! Let's pretty-print simple sexps!  We want to pretty print sexps like
//!
//! ```lisp
//! (1 2 3)
//! ```
//! or, if the line would be too long, like
//!
//! ```lisp
//! ((1)
//!  (2 3)
//!  (4 5 6))
//! ```
//!
//! A _simple symbolic expression_ consists of a numeric _atom_ or a nested ordered _list_ of
//! symbolic expression children.
//!
//! ```rust
//! # use prettyless::*;
//! enum SExp {
//!     Atom(u32),
//!     List(Vec<SExp>),
//! }
//! use SExp::*;
//! # fn main() { }
//! ```
//!
//! We define a simple conversion to a [Doc](enum.Doc.html).  Atoms are rendered as strings; lists
//! are recursively rendered, with spaces between children where appropriate.  Children are
//! [nested]() and [grouped](), allowing them to be laid out in a single line as appropriate.
//!
//! ```rust
//! # use prettyless::*;
//! # enum SExp {
//! #     Atom(u32),
//! #     List(Vec<SExp>),
//! # }
//! # use SExp::*;
//! impl SExp {
//!     /// Return a pretty printed format of self.
//!     pub fn to_doc(&self) -> RcDoc {
//!         match *self {
//!             Atom(ref x) => RcDoc::as_string(x),
//!             List(ref xs) =>
//!                 RcDoc::text("(")
//!                     .append(RcDoc::intersperse(xs.into_iter().map(|x| x.to_doc()), Doc::line()).nest(1).group())
//!                     .append(RcDoc::text(")"))
//!         }
//!     }
//! }
//! # fn main() { }
//! ```
//!
//! Next, we convert the [Doc](enum.Doc.html) to a plain old string.
//!
//! ```rust
//! # use prettyless::*;
//! # enum SExp {
//! #     Atom(u32),
//! #     List(Vec<SExp>),
//! # }
//! # use SExp::*;
//! # impl SExp {
//! #     /// Return a pretty printed format of self.
//! #     pub fn to_doc(&self) -> BoxDoc {
//! #         match *self {
//! #             Atom(ref x) => BoxDoc::as_string(x),
//! #             List(ref xs) =>
//! #                 BoxDoc::text("(")
//! #                     .append(BoxDoc::intersperse(xs.into_iter().map(|x| x.to_doc()), Doc::line()).nest(1).group())
//! #                     .append(BoxDoc::text(")"))
//! #         }
//! #     }
//! # }
//! impl SExp {
//!     pub fn to_pretty(&self, width: usize) -> String {
//!         let mut w = Vec::new();
//!         self.to_doc().render(width, &mut w).unwrap();
//!         String::from_utf8(w).unwrap()
//!     }
//! }
//! # fn main() { }
//! ```
//!
//! And finally we can test that the nesting and grouping behaves as we expected.
//!
//! ```rust
//! # use prettyless::*;
//! # enum SExp {
//! #     Atom(u32),
//! #     List(Vec<SExp>),
//! # }
//! # use SExp::*;
//! # impl SExp {
//! #     /// Return a pretty printed format of self.
//! #     pub fn to_doc(&self) -> BoxDoc {
//! #         match *self {
//! #             Atom(ref x) => BoxDoc::as_string(x),
//! #             List(ref xs) =>
//! #                 BoxDoc::text("(")
//! #                     .append(BoxDoc::intersperse(xs.into_iter().map(|x| x.to_doc()), Doc::line()).nest(1).group())
//! #                     .append(BoxDoc::text(")"))
//! #         }
//! #     }
//! # }
//! # impl SExp {
//! #     pub fn to_pretty(&self, width: usize) -> String {
//! #         let mut w = Vec::new();
//! #         self.to_doc().render(width, &mut w).unwrap();
//! #         String::from_utf8(w).unwrap()
//! #     }
//! # }
//! # fn main() {
//! let atom = SExp::Atom(5);
//! assert_eq!("5", atom.to_pretty(10));
//! let list = SExp::List(vec![SExp::Atom(1), SExp::Atom(2), SExp::Atom(3)]);
//! assert_eq!("(1 2 3)", list.to_pretty(10));
//! assert_eq!("\
//! (1
//!  2
//!  3)", list.to_pretty(5));
//! # }
//! ```
//!
//! ## Advanced usage
//!
//! There's a more efficient pattern that uses the [DocAllocator](trait.DocAllocator.html) trait, as
//! implemented by [BoxAllocator](struct.BoxAllocator.html), to allocate
//! [DocBuilder](struct.DocBuilder.html) instances.  See
//! [examples/trees.rs](https://github.com/freebroccolo/pretty.rs/blob/master/examples/trees.rs#L39)
//! for this approach.
//!
//! ## Line width
//!
//! Layout decisions are local, so the guarantee is: a text node never lands past
//! the width unless the node had no alternative left to take.
//!
//! * A [group](DocBuilder::group) is flattened when its own flat content plus the
//!   rest of the line fits. The rest of the line is measured with the *fallback*
//!   branch of a [union](DocBuilder::union) in it, so a group can break earlier
//!   than the rendered line needs.
//! * A union keeps its first branch when that branch's own output fits, measured
//!   from the column the union starts at. Text that follows the union is not part
//!   of that decision and can exceed the width; the branch taken as a fallback is
//!   never measured.
//! * A document that has no alternative left renders past the width rather than
//!   dropping or splitting text.
//!
//! Text nodes are never split, reordered or dropped: rendering only inserts
//! spaces, breaks and indentation.
//!
//! ## Indentation
//!
//! A break's indentation is written according to
//! [IndentationPolicy](struct.IndentationPolicy.html), chosen per render call.
//! `Eager`, the default and the behavior of upstream `pretty`, writes it after
//! the terminator, so blank lines and a trailing break carry trailing spaces;
//! `Deferred` postpones it until content on the new line commits it.

mod alloc;
mod builder;
pub mod combinators;
mod doc;
pub mod prelude;
mod render;
pub mod text;
pub(crate) mod visitor;

pub use alloc::{Arena, BoxAllocator, DocAllocator, RcAllocator};
pub use builder::DocBuilder;
pub use doc::{BoxDoc, BuildDoc, Doc, DocPtr, RcDoc, RefDoc};
pub use render::{FmtWrite, IndentationPolicy, IoWrite, LineEnding, Render, RenderOptions};

/// Trait for types which can be converted to a `Document`
pub trait Pretty<'a, D>
where
    D: ?Sized + DocAllocator<'a>,
{
    /// Converts `self` into a document
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D>;
}

impl<'a> Pretty<'a, BoxAllocator> for BoxDoc<'a> {
    #[inline]
    fn pretty(self, allocator: &'a BoxAllocator) -> DocBuilder<'a, BoxAllocator> {
        DocBuilder(allocator, self.into())
    }
}

impl<'a> Pretty<'a, RcAllocator> for RcDoc<'a> {
    #[inline]
    fn pretty(self, allocator: &'a RcAllocator) -> DocBuilder<'a, RcAllocator> {
        DocBuilder(allocator, self.into())
    }
}

impl<'a> Pretty<'a, Arena<'a>> for RefDoc<'a> {
    #[inline]
    fn pretty(self, allocator: &'a Arena<'a>) -> DocBuilder<'a, Arena<'a>> {
        DocBuilder(allocator, self.into())
    }
}

impl<'a, D> Pretty<'a, D> for BuildDoc<'a, D::Doc>
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        DocBuilder(allocator, self)
    }
}

impl<'a, D> Pretty<'a, D> for Doc<'a, D::Doc>
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        DocBuilder(allocator, self.into())
    }
}

impl<'a, D> Pretty<'a, D> for DocBuilder<'a, D>
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, _: &'a D) -> DocBuilder<'a, D> {
        self
    }
}

impl<'a, D, T> Pretty<'a, D> for Option<T>
where
    D: ?Sized + DocAllocator<'a>,
    T: Pretty<'a, D>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        match self {
            Some(x) => x.pretty(allocator),
            None => allocator.nil(),
        }
    }
}

impl<'a, D> Pretty<'a, D> for &'a str
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        allocator.text(self)
    }
}

impl<'a, D> Pretty<'a, D> for &'a String
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        self[..].pretty(allocator)
    }
}

impl<'a, D> Pretty<'a, D> for String
where
    D: ?Sized + DocAllocator<'a>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        allocator.text(self)
    }
}

impl<'a, D, S> Pretty<'a, D> for std::borrow::Cow<'a, S>
where
    D: ?Sized + DocAllocator<'a>,
    S: ?Sized + ToOwned,
    &'a S: Pretty<'a, D>,
    S::Owned: Pretty<'a, D>,
{
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        match self {
            std::borrow::Cow::Borrowed(s) => s.pretty(allocator),
            std::borrow::Cow::Owned(s) => s.pretty(allocator),
        }
    }
}

impl<'a, D, T, const N: usize> Pretty<'a, D> for [T; N]
where
    D: ?Sized + DocAllocator<'a>,
    T: Pretty<'a, D>,
{
    /// Concat items of self with arena.
    ///
    /// ```
    /// use prettyless::{Arena, DocAllocator, Pretty};
    /// let arena = Arena::new();
    ///
    /// let doc = arena.text("#") + ["1", "2", "3", "4"];
    /// assert_eq!(doc.print(80).to_string(), "#1234");
    ///
    /// let doc = ["a", "b", "c"].pretty(&arena);
    /// assert_eq!(doc.print(80).to_string(), "abc");
    /// ```
    #[inline]
    fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
        allocator.concat(self)
    }
}

// the muncher: each invocation generates an impl for the current length,
// then calls itself on the remaining identifiers (dropping the first identifier).
macro_rules! impl_pretty_for_tuples {
    ($head:ident $($rest:ident)*) => {
        impl<'a, D, $head, $($rest),*> Pretty<'a, D> for ($head, $($rest),*)
        where
            D: ?Sized + DocAllocator<'a>,
            $head: Pretty<'a, D>,
            $($rest: Pretty<'a, D>),*
        {
            /// Concatenates all items of the tuple with the given allocator.
            #[allow(non_snake_case, unused_mut)]
            #[inline]
            fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
                let ($head, $($rest),*) = self;
                let mut doc = allocator.pretty($head);
                $(
                    doc = doc.append($rest);
                )*
                doc
            }
        }

        impl_pretty_for_tuples!($($rest)*);
    };

    () => {
        impl<'a, D> Pretty<'a, D> for ()
        where
            D: ?Sized + DocAllocator<'a>,
        {
            /// The unit type pretty-prints as the empty document.
            #[inline]
            fn pretty(self, allocator: &'a D) -> DocBuilder<'a, D> {
                allocator.nil()
            }
        }
    };
}

// kick off the recursion with T0..T15
impl_pretty_for_tuples!(T0 T1 T2 T3 T4 T5 T6 T7 T8 T9 T10 T11 T12 T13 T14 T15);

/// Concatenates a number of documents (or values that can be converted into a document via the
/// `Pretty` trait, like `&str`)
///
/// ```
/// use prettyless::{docs, Arena, DocAllocator};
/// let arena = &Arena::new();
/// let doc = docs![
///     arena,
///     "let",
///     arena.softline(),
///     "x",
///     arena.softline(),
///     "=",
///     arena.softline(),
///     Some("123"),
/// ];
/// assert_eq!(doc.print(80).to_string(), "let x = 123");
/// ```
#[macro_export]
macro_rules! docs {
    ($alloc: expr, $first: expr $(,)?) => {
        $crate::Pretty::pretty($first, $alloc)
    };
    ($alloc: expr, $first: expr $(, $rest: expr)+ $(,)?) => {{
        let mut doc = $crate::Pretty::pretty($first, $alloc);
        $(
            doc = doc.append($rest);
        )*
        doc
    }}
}

#[cfg(test)]
mod tests {
    #[test]
    fn test_pretty_tuples() {
        use crate::*;

        let arena = Arena::new();

        let doc = ().pretty(&arena);
        assert_eq!(doc.print(80).to_string(), "");

        let doc = ("1",).pretty(&arena);
        assert_eq!(doc.print(80).to_string(), "1");

        let doc = ("1", " + ").pretty(&arena);
        assert_eq!(doc.print(80).to_string(), "1 + ");

        let doc = ("1", " + ", "2", " = ", "3").pretty(&arena);
        assert_eq!(doc.print(80).to_string(), "1 + 2 = 3");

        // nested
        let doc = (("a", " * "), "b", (" = ", "c")).pretty(&arena);
        assert_eq!(doc.print(80).to_string(), "a * b = c");
    }
}
