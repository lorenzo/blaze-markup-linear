# blaze-markup-linear

A fast renderer for [blaze-markup](https://hackage.haskell.org/package/blaze-markup)
`Markup` (and so for [blaze-html](https://hackage.haskell.org/package/blaze-html)
`Html`) that produces a strict `Text` or `ByteString`. It writes the whole
document into one growing buffer using
[text-builder-linear](https://hackage.haskell.org/package/text-builder-linear).

```haskell
import Data.ByteString (ByteString)
import Data.Text (Text)
import Text.Blaze.Html5 (Html)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Renderer.Linear (renderMarkup, renderMarkupBS)

page :: Html
page = H.p "Hello, world!"

asText :: Text
asText = renderMarkup page          -- "<p>Hello, world!</p>"

asBytes :: ByteString
asBytes = renderMarkupBS page       -- the same, UTF-8 encoded
```

`renderMarkupInto :: MarkupM a -> Buffer %1 -> Buffer` appends rendered markup
to a text-builder-linear `Buffer`, so markup can be built into a larger
document without an intermediate copy.

## Output

The output is exactly that of `Text.Blaze.Renderer.Text`: `<`, `>`, `&`, `"`
and `'` are escaped and every other character is kept. The test suite checks
this against blaze-markup's renderer on randomly generated markup covering
every constructor.

blaze-markup's `Text.Blaze.Renderer.Utf8` differs in one way: it silently drops
control characters other than tab, line feed and carriage return, and DEL.
This package keeps them, like the Text and String renderers.

## When to use it

Use it when you need the whole document at once, as a strict `Text` or
`ByteString`. It doesn't stream: if you want to send a large document while it
is still being rendered, keep using `Text.Blaze.Renderer.Utf8`.

## Performance

Time to render, GHC 9.14.1 on aarch64 Linux (`cabal bench`). The ratios
compare like with like: strict `Text` against blaze's Text renderer plus
`toStrict`, strict `ByteString` against blaze's Utf8 renderer plus `toStrict`.

| document | blaze Text → strict | **linear `Text`** | blaze Utf8 → strict | **linear `ByteString`** |
|---|---:|---:|---:|---:|
| 1000 × 10 table | 2.11 ms | **0.28 ms** (0.13×) | 0.86 ms | **0.28 ms** (0.33×) |
| article, a node per word | 6.36 ms | **0.64 ms** (0.10×) | 1.33 ms | **0.63 ms** (0.47×) |
| 5000 short paragraphs | 3.88 ms | **0.43 ms** (0.11×) | 0.89 ms | **0.44 ms** (0.50×) |
| text full of `<>&"'` | 7.43 ms | **0.72 ms** (0.10×) | 1.01 ms | **0.70 ms** (0.69×) |
| 2000 elements × 5 attributes | 2.67 ms | **0.29 ms** (0.11×) | 0.78 ms | **0.30 ms** (0.39×) |
| 500 nested elements | 95 µs | **15 µs** (0.16×) | 49 µs | **16 µs** (0.33×) |
| 1000-row table, Hamlet-style static chunks | 1.44 ms | **0.13 ms** (0.09×) | 0.17 ms | **0.14 ms** (0.82×) |

It also allocates far less: 0.8 MB instead of 43 MB (Text) or 7.9 MB (Utf8)
for the article.

Templates compiled by Hamlet are mostly static markup, which every renderer
copies as is, so the gain there is smaller.

## Requirements

Tested with GHC 9.12 and 9.14. It uses `LinearTypes` and needs `text` 2.0 or later.

The renderer pattern-matches on the constructors exported by
`Text.Blaze.Internal`. They have been stable since blaze-markup 0.8, and the
upper bound on blaze-markup guards against changes.
