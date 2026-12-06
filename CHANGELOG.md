# Changelog

## 0.1.0.1

* Copy UTF-8 `ByteString` content (the static parts of Hamlet templates)
  straight into the buffer instead of decoding it to `Text` first.
* Write `String` content character by character instead of packing it.

## 0.1.0.0

* Initial release: `renderMarkup`, `renderMarkupBS` and `renderMarkupInto`.
