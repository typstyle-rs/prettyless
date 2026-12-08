# Changelog

## Unreleased

### Changed

- **Breaking:** `Doc` is now `#[non_exhaustive]` so future releases can add document variants. Downstream matches on `Doc` must include a catch-all arm.

## v0.4.1 (2026-11-29)

### Performance

- Reduce duplicated code in downstream builds by sharing document construction across operand types in `DocBuilder::append`, `union`, and `partial_union`. Add inlining hints to `Pretty::pretty` implementations and builder operators.

## v0.4.0 (2026-10-11)

### Added

- `RenderOptions`, with public fields and fluent setters, and `Doc::render_with`, `render_fmt_with`, `render_raw_with`, and `print_with`. The struct is `#[non_exhaustive]` so future options stay additive. Existing width-based entry points retain LF line endings and eager indentation.
- `LineEnding::{Lf, Crlf}` for structural document breaks. Embedded text is written verbatim; line terminators do not affect fitting or contextual columns.
- `Pretty` implementations for tuples of up to 16 elements, including the unit tuple, concatenate their items using the selected allocator.
- `Doc::WeakSpace` and `Doc::WeakLine` weak whitespace primitives: a weak space is omitted at the start of a line and dropped at its end unless a line suffix commits it, and a weak line is a break skipped when its line has no nonempty text, with no flat alternative of its own (`flat_alt` supplies one). Constructors: `DocAllocator::weak_space`/`weak_line`, the `weak_line`/`weak_space` statics of `Doc`, `BuildDoc`, `BoxDoc` and `RcDoc`, and the `weak_space`/`weak_line` combinators.
- `IndentationPolicy`, which controls when a break writes its indentation, selected through the new `RenderOptions::indentation_policy` field or `RenderOptions::with_indentation_policy`.
- `combinators` module: allocator-free combinators implementing `Pretty`. `nil`, `fail`, `hard_line`, `line_or_nil`, `line_or_space`, `soft_line_or_nil`, `soft_line_or_space`, `space`, `spaces`, `weak_space`, `weak_line`, `as_string`, `expand_parent`, `line_suffix`, `nest`/`indent`/`dedent`, `group`, `align`, `dedent_to_root`, `flatten`, `union`, `partial_union`, `flat_alt`, `concat`, `intersperse`, `repeat`, and (under `contextual`) `on_column`/`on_nesting`.
- `prelude` re-exports the combinators.
- `intersperse(separator)(docs)` and `repeat(times)(doc)` are curried like `nest(offset)(doc)`; the returned function clones the separator, so it can be applied repeatedly.
- `Doc::MultilineText` and `DocAllocator::multiline_text`: a document holding one borrowed or owned source string whose embedded breaks — LF, CRLF or a lone CR, counting CRLF once — are fixed breaks. Empty input yields `nil` and input without breaks is a `text` node, keeping multiline interpretation explicit. The first line starts at the current position; lines after an embedded break act as if dedented to the root: the payload's terminators, spaces and tabs are preserved verbatim (`RenderOptions::line_ending` applies only to structural breaks), the column restarts at zero with no pending generated indentation under either indentation policy, and pending line suffixes stay queued until the next structural break or the end of rendering, never inside the payload. The node cannot fit flat (`flat_alt` supplies an alternative), `union` measures every line of its preferred branch, `partial_union` only through the first break, and forcing it flat fails like a hard line. Constructors: `DocAllocator::multiline_text`, the `multiline_text` statics of `Doc`, `BuildDoc`, `BoxDoc` and `RcDoc`, and the `multiline_text` combinator. The boxed `MultilineTextData` payload caches line byte ranges, display widths and terminator spans without enlarging the other `Doc` variants.

### Changed

- Rust edition is now 2024, requiring Rust 1.85 or newer.
- **Breaking:** the new `Doc::WeakSpace` and `Doc::WeakLine` variants require updating exhaustive matches on `Doc`.
- `hard_line` replaces the deprecated `hardline` spelling; the old constructors remain available for migration.
- **Behavior:** a break's indentation is written according to `RenderOptions::indentation_policy`. `Eager`, the default, keeps the previous output; `Deferred` omits the indentation of blank lines and of a trailing break, leaving it to be committed by the next nonempty text or a line suffix.
- **Behavior:** `DocBuilder::indent`/`dedent` and `combinators::indent`/`dedent` panic on offsets above `isize::MAX` instead of silently reinterpreting them as negative offsets.
- **Behavior:** a hard break fails when explicitly forced flat. `DocBuilder::flatten` already turned a direct `HardLine` into `Fail`; the renderer now also fails on a `HardLine` reached in flat mode (inside `Flatten` or a flat branch), so the result no longer depends on whether the same content is represented as one node or several. Groups already rejected such content through fitting; rendering now agrees.
- **Performance:** nested `union` branches reuse accepted output buffers when their parent is empty, avoiding repeated allocation and copying at each nesting level. Local release probes with a 1 MiB payload rendered to a discard sink observed about 10.9 ms before refinement and 0.54 ms afterward at depth 32 (roughly 20× faster). These separate runs used different document shapes, so the gain is indicative rather than an isolated measurement of buffer reuse. Parents that already contain output still copy the accepted bytes.

### Fixed

- Preserve line suffixes when speculating over `union` and `partial_union` branches, so rejected branches do not lose or duplicate pending suffixes.
- Track nesting correctly during contextual fitting, so `on_nesting` sees the same nesting as rendering.
- Reject zero-progress, oversized, and non-UTF-8-boundary counts from `Render::write_str` through the new default `Render::write_fault` method instead of hanging or panicking. `IoWrite` still handles byte-oriented partial writes through its direct `write_str_all` implementation.

### Performance

- Release rejected union-branch scratch state earlier and share column/command handling between rendering and fitting.

### Maintenance

- Add criterion regression benchmarks for the construction and rendering hot paths, weak whitespace and the indentation policy, line suffixes, union buffer reuse, and multiline text (`hot_paths`, `weak_whitespace`, `whitespace_policy`, `line_suffixes`, `union_buffers`, `multiline_text`). Every benchmark asserts exact output before timing, so a wrong layout fails the run instead of reporting a number.
- Migrate the test suite to `insta` snapshot tests; `criterion` is bumped to 0.8 and the `difference` and `expect-test` dev-dependencies are dropped.
- Add a tag-triggered GitHub release workflow with feature-combination tests, package verification, crates.io Trusted Publishing, and GitHub Release notes extracted from this changelog. See `RELEASING.md` for setup and recovery.

## v0.3.0 (2025-07-17)

### Added

- `Doc::Align`
- `Doc::DedentToRoot`, `DocBuilder::dedent_to_root`
- `Doc::ExpandParent`, `DocAllocator::expand_parent`
- `Doc::LineSuffix`, `DocAllocator::line_suffix`, `DocBuilder::as_line_suffix`
- `Doc::is_nil`
- `DocAllocator::ascii_text` (skips `is_ascii` checks)
- `DocBuilder::into_ref`
- `DocBuilder::indent` and `DocBuilder::dedent` (shorthand for `DocBuilder::nest` with unsigned argument)
- `[T; N]::pretty` (easier concatenation)

### Changed

- **Breaking:** Contextual functions (`DocAllocator::on_column`, `DocAllocator::on_nesting`) and related types are now optional under the `contextual` feature
- `DocBuilder::align` works without contextual functions
- **Breaking:** Removed `DocBuilder::hang` and the old `DocBuilder::indent` (use `doc.nest(n).align()` or `(doc + allocator.spaces(n)).nest(n).align()`)
- Arena now avoids allocating common single-character string literals (e.g. `" "`, `";"`)
- **Breaking:** `SmallText` and `Text::Small` variant are now optional under the `small-text` feature.

## v0.2.0 (2025-07-07)

We have made significant refactoring of the codebase to optimize readability, make naming more intuitive, and added new features.

There are a large number of API changes, please check the code to understand the migration.

### Added

- `DocBuilder::when_group_flat` (equivalent to `nil.flat_alt(self)`) and `DocBuilder::when_group_break` (equivalent to `self.flat_alt(nil)`)
- `DocAllocator::spaces` (create a document of n spaces)
- `DocBuilder::repeat` (repeat self n times)
- `Doc::PartialUnion` variant and `DocBuilder::partial_union` (like `union` but only tries fitting on the first line)
- `Doc::Flatten` variant and `DocBuilder::flatten` (force the document to always render flat)
- `Arena::len` and `Arena::is_empty`

### Changed

- Bump Rust edition to 2021
- Upgrade `unicode-width` to 0.2
- **Breaking:** Rename some variants of `Doc` for clarity
- **Breaking:** Rename the printing function `Doc::pretty` → `Doc::print` to avoid ambiguity
- Make `Debug` output for `Doc` more compact and fix matching of `SoftLine`

### Removed

- Removed `Affixes`
- Drop `Doc:Annotated` and `termcolor` features (breaking change)

## v0.1.0

Forked project. No change other than renaming.

## Upstream History

All original changelog entries from the upstream project.

<a name="v0.12.4"></a>

### v0.12.4 (2025-03-14)

#### Features

- Avoid stack overflow on right-biased append docs

<a name="v0.12.3"></a>

### v0.12.3 (2023-09-21)

#### Features

- Implement Pretty for Cow ([5897df33](https://github.com/Marwes/pretty.rs/commit/5897df33008890d434d2948f6c3c0f692c70eeae))

<a name="v0.12.2"></a>

### v0.12.2 (2023-09-21)

#### Bug Fixes

- CJK characters display width ([d1cdc4ef](https://github.com/Marwes/pretty.rs/commit/d1cdc4ef961864743e66bd245985549d58228aaf))

<a name="v0.12.1"></a>

### v0.12.1 (2023-04-19)

#### Bug Fixes

- Don't leak the indentation of earlier documents into latter ones ([430bb457](https://github.com/Marwes/pretty.rs/commit/430bb4571f77362c45451063aba728d232503677))

<a name="v0.12.0"></a>

### v0.12.0 (2023-03-30)

#### Features

- Add the BlockDoc formatter ([d4106e4e](https://github.com/Marwes/pretty.rs/commit/d4106e4e28d826755d36028d0cc57769d1261e44))

#### Bug Fixes

- Make `RcDoc` a wrapper around `Rc<Doc>`, not `Box<Doc>`

<a name="v0.11.3"></a>

### v0.11.3 (2022-04-21)

<a name="v0.11.2"></a>

### v0.11.2 (2021-12-15)

#### Features

- Implement Add/AddAssign on DocBuilder ([45e085a4](https://github.com/Marwes/pretty.rs/commit/45e085a4bd5737c66be8654ab30dae2fd6aa5a08))

<a name="v0.11.1"></a>

### v0.11.1 (2021-12-10)

#### Bug Fixes

- Allow &String in the docs! macro again ([e02bdc8f](https://github.com/Marwes/pretty.rs/commit/e02bdc8f24f251a496529fc79fcb243da816ddee))

<a name="v0.11.0"></a>

### v0.11.0 (2021-12-10)

#### Features

- Use display width during rendering ([b88f123a](https://github.com/Marwes/pretty.rs/commit/b88f123a3dba6f2f269d4c9f38961765238983a8), closes [#67](https://github.com/Marwes/pretty.rs/issues/67))
- Introduce the Pretty trait ([84a41d3d](https://github.com/Marwes/pretty.rs/commit/84a41d3daf2adfb6d3d8aa5806e12ff26bd4e3b7))
- Implement Deref for DocBuilder ([97602f36](https://github.com/Marwes/pretty.rs/commit/97602f36aff8c0a3a5895a9d6348fea424a5fb2c))
- Implement Debug on DocBuilder ([05bc8b76](https://github.com/Marwes/pretty.rs/commit/05bc8b76e05fc8dd0fbd425987c5597dab8a860c))
- Debug print Line documents ([063052d5](https://github.com/Marwes/pretty.rs/commit/063052d5ac4ef484ab3988547fa373824ed975fd))
- Debug print sotfline\_ docs in a shortform ([b64b8b37](https://github.com/Marwes/pretty.rs/commit/b64b8b37f5cb23830ce37ce0ee475af5a28998ed))
- Debug print sotfline docs in a shortform ([86915fea](https://github.com/Marwes/pretty.rs/commit/86915fea79ddcb02f1cc32f6f23229a3dbd9fee5))

#### Performance

- convert empty text to Nil docs ([91931342](https://github.com/Marwes/pretty.rs/commit/91931342315c0500f93cfbf3f4f97f774d2192ae))
- No need to group on individual text components ([9a67247b](https://github.com/Marwes/pretty.rs/commit/9a67247b725380607d315e8117cf757eca5f0b82))

<a name="v0.7.0"></a>

### v0.7.0 (2019-12-01)

#### Breaking Changes

- Rename space to line and newline to hardline ([a011c1b0](https://github.com/Marwes/pretty.rs/commit/a011c1b05d26257c5b529eaa973073d94522225c), breaks [#](https://github.com/Marwes/pretty.rs/issues/))

#### Features

- Add RcDoc ([f7c675fc](https://github.com/Marwes/pretty.rs/commit/f7c675fc9d6eb2142f71033cffa4bfac5749b1bc))
- Add convenience combinators for enclosing documents ([5358b6ed](https://github.com/Marwes/pretty.rs/commit/5358b6edd562b082ec9f1f89503f2eea7f2f8aaa))
- Add softline ([3802a856](https://github.com/Marwes/pretty.rs/commit/3802a8566c51ec2819ab485b194d0e14f6ccc1c0))
- Rename space to line and newline to hardline ([a011c1b0](https://github.com/Marwes/pretty.rs/commit/a011c1b05d26257c5b529eaa973073d94522225c), breaks [#](https://github.com/Marwes/pretty.rs/issues/))
- Add nesting and align ([713f5a98](https://github.com/Marwes/pretty.rs/commit/713f5a984d8bea0afa0f82af92b0b5148f853b4b))
- Add the width document ([927583e9](https://github.com/Marwes/pretty.rs/commit/927583e948f979966626d0819acffbba1522acda))
- Introduce the Column document ([f78cd2ea](https://github.com/Marwes/pretty.rs/commit/f78cd2ea9b366a9d2d1ae1a2fd93adf1807ff20b))

#### Bug Fixes

- Allow usize::max_value as a width ([340f6685](https://github.com/Marwes/pretty.rs/commit/340f6685ca08cd7adaee1599efaec8b4b403c137), closes [#53](https://github.com/Marwes/pretty.rs/issues/53))

<a name="v0.5.0"></a>

### v0.5.0 (2018-06-16)

#### Breaking Changes

- Change the type parameter order so attributes can be defaulted ([ba08cedc](https://github.com/Marwes/pretty.rs/commit/ba08cedcdfe2ce117d757ab5bc0fcfb4d2a7a6b6), breaks [#](https://github.com/Marwes/pretty.rs/issues/))

#### Features

- Allow custom attributes to be rendered ([07c8ac03](https://github.com/Marwes/pretty.rs/commit/07c8ac03178c00a3d28a02b7395701b59d6abe4d))
- Permit newlines in text documents ([d11ad4be](https://github.com/Marwes/pretty.rs/commit/d11ad4bee656f67fba42fcc50988d7aa7a271a7e))
