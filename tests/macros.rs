#[macro_export]
macro_rules! chain {
    ($first: expr $(, $rest: expr)* $(,)?) => {{
        #[allow(unused_mut)]
        let mut doc = DocBuilder(&BoxAllocator, $first.into());
        $(
            doc = doc.append($rest);
        )*
        doc.into_doc()
    }}
}

/// Snapshots `doc`, rendered at `size`.
///
/// `size` defaults to 70; pass it explicitly only when the test depends on a specific width.
/// `doc` is any document, so the expansion works for every allocator.
#[macro_export]
macro_rules! test_snapshot {
    ($size:expr, $doc:expr, @$expected:literal) => {
        insta::assert_snapshot!($doc.print($size).to_string(), @$expected)
    };
    ($doc:expr, @$expected:expr) => {
        test_snapshot!(70, $doc, @$expected)
    };
}

/// Builds `doc` as a document for the tests that must store one: arrays, loops and snapshots.
///
/// `doc` is anything implementing `Pretty`. The one-argument form builds with `BoxAllocator`;
/// pass an allocator first, as in `doc!(&arena, list)`, to build for another allocator.
#[macro_export]
macro_rules! doc {
    ($allocator:expr, $doc:expr) => {
        $allocator.pretty($doc)
    };
    ($doc:expr) => {
        doc!(&BoxAllocator, $doc)
    };
}

/// Asserts that `doc`, rendered at `size`, is exactly `expected`.
///
/// `size` defaults to 80; pass it explicitly only when the test depends on a specific width.
/// `doc` is anything implementing `Pretty`, such as a tuple of documents or a `DocBuilder`.
/// Like [`doc!`], the expansion builds with the caller's `BoxAllocator` and `DocAllocator`
/// imports.
#[macro_export]
macro_rules! assert_print {
    ($size:expr, $doc:expr, $expected:expr) => {
        assert_eq!(doc!($doc).print($size).to_string(), $expected)
    };
    ($doc:expr, $expected:expr) => {
        assert_print!(80, $doc, $expected)
    };
}

/// Asserts that `doc`, rendered with `options`, is exactly `expected`.
///
/// Like [`assert_print!`], the expansion uses the caller's `BoxAllocator` and `DocAllocator`
/// imports, and `doc` is anything implementing `Pretty`.
#[macro_export]
macro_rules! assert_print_with {
    ($options:expr, $doc:expr, $expected:expr) => {
        assert_eq!(doc!($doc).print_with($options).to_string(), $expected)
    };
}

/// Asserts that `doc` fails to render at `size`.
///
/// Like [`assert_print!`], the expansion uses the caller's `BoxAllocator` and `DocAllocator`
/// imports, and `doc` is anything implementing `Pretty`.
#[macro_export]
macro_rules! assert_print_fails {
    ($size:expr, $doc:expr) => {{
        let mut rendered = String::new();
        let result =
            std::fmt::Write::write_fmt(&mut rendered, format_args!("{}", doc!($doc).print($size)));
        assert!(result.is_err(), "rendering at width {} succeeded", $size);
    }};
}
