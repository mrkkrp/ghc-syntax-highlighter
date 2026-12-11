## GHC syntax highlighter 0.0.15.0

* Fixed the bug when `tokenizeHaskell` returned `Nothing` for code with
  multiline string literals (`MultilineStrings`). [PR
  51](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/51).

* Added `tokenizeHaskellWithLoc`, which gives the location of every chunk
  of the input along with the chunk, including the chunks of white space.
  [Issue 21](https://github.com/mrkkrp/ghc-syntax-highlighter/issues/21),
  [PR 52](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/52).

* `tokenizeHaskellLoc` now tags `LANGUAGE` and `OPTIONS_GHC` pragmas with
  `PragmaTok` rather than `CommentTok`, as `tokenizeHaskell` does. [PR
  52](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/52).

## GHC syntax highlighter 0.0.14.0

* Uses `ghc-lib-parser-9.14.x.x`. [PR
  48](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/48).

## GHC syntax highlighter 0.0.13.0

* Uses `ghc-lib-parser-9.12.x.x`. [PR
  43](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/43).

## GHC syntax highlighter 0.0.12.0

* Uses `ghc-lib-parser-9.10.x.x`. [PR
  41](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/41).

## GHC syntax highlighter 0.0.11.0

* Uses `ghc-lib-parser-9.8.x.x`. [PR
  38](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/38).

## GHC syntax highlighter 0.0.10.0

* Uses `ghc-lib-parser-9.6.x.x`. [PR
  31](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/31).

## GHC syntax highlighter 0.0.9.0

* Uses `ghc-lib-parser-9.4.1.x`. [PR
  27](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/27).

## GHC syntax highlighter 0.0.8.0

* Uses `ghc-lib-parser-9.2.1.x`. [PR
  24](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/24).

## GHC syntax highlighter 0.0.7.0

* Uses `ghc-lib-parser-9.0.1.x`. [PR
  23](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/23).

## GHC syntax highlighter 0.0.6.0

* Uses `ghc-lib-parser-8.10.x`. [PR
  16](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/16).

## GHC syntax highlighter 0.0.5.0

* Uses `ghc-lib-parser`. [PR
  13](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/13).

## GHC syntax highlighter 0.0.4.1

* Works with GHC 8.8. [PR
  11](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/11).

* Dropped support for GHC 8.2.

## GHC syntax highlighter 0.0.4.0

* Implemented highlighting of file header pragmas such as `OPTIONS_GHC` and
  `LANGUAGE`. They are not handled by the GHC lexer, so custom code were
  added for this purpose. [Issue
  4](https://github.com/mrkkrp/ghc-syntax-highlighter/issues/4), [PR
  9](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/9).

## GHC syntax highlighter 0.0.3.1

* Fixed the bug when certain extensions such as `-XLambdaCase` were not
  enabled when the code was compiled with GHC 8.6. [PR
  8](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/8).

## GHC syntax highlighter 0.0.3.0

* Compiles with GHC 8.6. [PR
  6](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/6).

## GHC syntax highlighter 0.0.2.0

* Added `Loc` and `tokenizeHaskellLoc`. [Issue
  2](https://github.com/mrkkrp/ghc-syntax-highlighter/issues/2), [PR
  3](https://github.com/mrkkrp/ghc-syntax-highlighter/pull/3).

## GHC syntax highlighter 0.0.1.0

* Initial release.
