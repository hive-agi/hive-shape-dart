# hive-shape-dart

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-dart.svg)](https://clojars.org/io.github.hive-agi/hive-shape-dart)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-dart)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-dart/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-dart/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-dart/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The Dart half of the shape substrate. A declaration vocabulary taken from
`package:analyzer`, malli value objects, AST-exact extents, and edits whose
oracle is `dart format`.

Leaf lib. Depends *down* on `hive-shape` and never on `hive-carto`. It mounts as
the `hive.shape.dart` IAddon, which registers the `:dart` tier into
`hive-shape.lang.registry`. hive-carto finds the tier there, so `carto
read-form`, `write-form`, `insert-form`, `index` and `refs` work on `.dart`
files.

## Install

```clojure
io.github.hive-agi/hive-shape-dart {:mvn/version "0.2.1"}
```

## Runtime requirement

A Dart SDK (standalone or Flutter). `dart` is found through hive-shape's
toolchain ladder: config.edn `[:formatters :dart :binary]`, then
`HIVE_SHAPE_DART`, then a search of common SDK locations, then `PATH`.

The analyzer helper (`resources/dartast`) ships as source plus its
`pubspec.lock`. The first call compiles it into
`~/.cache/hive-shape-dart/<key>` with `dart pub get` (offline first) and
`dart compile exe`, which takes about 15 s. Later calls run the executable. The
key covers the helper's bytes and the SDK version.

## Tests

`clojure -M:test` runs the suite. Without a Dart SDK the tests that need one
pass and say they measured nothing. CI sets
`HIVE_SHAPE_DART_REQUIRE_TOOLCHAIN`, so there a test that could not measure fails.

## Namespaces

| ns | what it holds |
|---|---|
| `hive-shape-dart.port` | `IAstSource`, `IFormatter` |
| `hive-shape-dart.boundary.*` | `dart` resolution, the analyzer helper, `dart format` |
| `hive-shape-dart.calc.*` | pure: lines, ids, AST walkers, edges, evidence |
| `hive-shape-dart.policy.*` | analyzer tag -> kind, the render law |
| `hive-shape-dart.vocab` | the derived declaration universe |
| `hive-shape-dart.{parse,render,edit,index,refs,imports,rewrite,evidence}` | the tier entries |
| `hive-shape-dart.descriptor` | the tier as an inert VALUE |
| `hive-shape-dart.dart-init` | the `hive.shape.dart` IAddon |

## Ids

    lib.src.store/Store            a top-level declaration
    lib.src.store/Store.save       a member of a class, mixin, enum or extension
    lib.src.store/library          the library itself (index only)

The module is the file's path under the package root, with `/` read as `.`.

## What the index states

| relation | when |
|---|---|
| `:imports` | library -> library, for a relative or `package:<self>/` URI |
| `:defines-method` | container -> method or constructor |
| `:inherits` | extends / with / implements / on, when exactly one visible type has that name |
| `:calls` | a call of a top-level function by bare or prefixed name, when exactly one visible function has that name |

No types are resolved, so `x.save()` is never an edge. `refs` reports every
identifier and type-name node with the name, never a string or a comment, and
gives each site a `:confidence`.

## Measured

- `hive-shape.lang.tck/conform`: 35 of 35 laws, 0 skipped, at all three rungs
  (`dev`-free: `clojure -M:test`).
- The declaration universe is derived by `dev/derive_vocab.clj` from
  analyzer 14.4.0's own `ast.dart`: 14 concrete declaration interfaces, all
  mapped (`policy.kind/unmapped` is empty).
- `dart format` over stdin reads no project configuration. Given `:path`
  (hive-shape passes it to `:verify`), the tier runs it with `--stdin-name`, and
  the project's `analysis_options.yaml` page width and language version apply.

Regenerate the vocabulary after bumping the analyzer pin:

    clojure -M:dev:no-runner   ;; then (require 'derive-vocab) (derive-vocab/derive!)

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
