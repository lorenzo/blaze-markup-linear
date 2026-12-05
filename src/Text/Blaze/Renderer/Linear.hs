{-# LANGUAGE LinearTypes       #-}
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Text.Blaze.Renderer.Linear
-- Copyright   : (c) 2026 José Lorenzo Rodríguez
-- License     : BSD-3-Clause
--
-- Render blaze 'Markup' to a strict 'Text' or 'ByteString' by writing into a
-- single growing buffer, using
-- [text-builder-linear](https://hackage.haskell.org/package/text-builder-linear).
--
-- The output is exactly that of "Text.Blaze.Renderer.Text": the same escaping
-- (@\<@, @>@, @&@, @\"@ and @\'@) and every other character kept as is.
-- Note that "Text.Blaze.Renderer.Utf8" differs here: it drops control
-- characters other than tab, line feed and carriage return, and DEL.
--
-- Use this module when you need the whole document at once. If you want to
-- stream a large document as it is rendered, use "Text.Blaze.Renderer.Utf8".
--
-- blaze-html's @Html@ is a synonym for 'Markup', so these functions render
-- HTML directly:
--
-- > import qualified Text.Blaze.Html5 as H
-- > import Text.Blaze.Renderer.Linear (renderMarkup)
-- >
-- > page :: Text
-- > page = renderMarkup (H.p "Hello, world!")
module Text.Blaze.Renderer.Linear
    ( renderMarkup
    , renderMarkupBS
    , renderMarkupInto
    ) where

import qualified Data.ByteString                 as B
import           Data.List                       (isInfixOf)
import           Data.Text                       (Text)
import qualified Data.Text                       as T
import           Data.Text.Builder.Linear.Buffer (Buffer, runBuffer,
                                                  runBufferBS, (|>), (|>.))
import           Data.Text.Encoding              (decodeUtf8)
import           Text.Blaze.Internal

-- | Render markup to a strict 'Text'.
--
-- @renderMarkup m == Data.Text.Lazy.toStrict ('Text.Blaze.Renderer.Text.renderMarkup' m)@
renderMarkup :: Markup -> Text
renderMarkup m = runBuffer (\b -> renderMarkupInto m b)

-- | Render markup to a strict, UTF-8 encoded 'ByteString'.
--
-- @renderMarkupBS m == Data.Text.Encoding.encodeUtf8 ('renderMarkup' m)@
renderMarkupBS :: Markup -> B.ByteString
renderMarkupBS m = runBufferBS (\b -> renderMarkupInto m b)

-- | Append rendered markup to a text-builder-linear 'Buffer', for building it
-- into a larger document without an intermediate copy.
renderMarkupInto :: MarkupM a -> Buffer %1 -> Buffer
renderMarkupInto = go noAttrs
{-# INLINE renderMarkupInto #-}

-- | Attributes are collected on the way down to the element they belong to,
-- as a function that writes them.
type Attrs = Buffer %1 -> Buffer

noAttrs :: Attrs
noAttrs b = b

go :: Attrs -> MarkupM a -> Buffer %1 -> Buffer
go attrs (Parent _ open close content) b =
    go noAttrs content (attrs (b |> getText open) |>. '>') |> getText close
go attrs (CustomParent tag content) b =
    closeTag tag (go noAttrs content (attrs (choice tag (b |>. '<')) |>. '>'))
go attrs (Leaf _ begin end _) b =
    attrs (b |> getText begin) |> getText end
go attrs (CustomLeaf tag close _) b =
    attrs (choice tag (b |>. '<')) |> (if close then " />" else ">")
go attrs (AddAttribute _ key value h) b =
    go (\x -> attrs (choice value (x |> getText key) |>. '"')) h b
go attrs (AddCustomAttribute key value h) b =
    go (\x -> attrs (choice value (choice key (x |>. ' ') |> "=\"") |>. '"'))
       h b
go _ (Content content _) b = choice content b
go _ (Comment comment _) b = choice comment (b |> "<!-- ") |> " -->"
go attrs (Append h1 h2) b = go attrs h2 (go attrs h1 b)
go _ (Empty _) b = b

closeTag :: ChoiceString -> Buffer %1 -> Buffer
closeTag tag b = choice tag (b |> "</") |>. '>'

-- | Write a 'ChoiceString', escaping it unless it is static or pre-escaped.
choice :: ChoiceString -> Buffer %1 -> Buffer
choice (Static s)     b = b |> getText s
choice (String s)     b = escape (T.pack s) b
choice (Text s)       b = escape s b
choice (ByteString s) b = b |> decodeUtf8 s
choice (PreEscaped x) b = case x of
    String s -> b |> T.pack s
    Text s   -> b |> s
    s        -> choice s b
choice (External x) b = case x of
    -- Drop external data containing "</", as the other renderers do.
    String s     -> if "</" `isInfixOf` s then b else b |> T.pack s
    Text s       -> if "</" `T.isInfixOf` s then b else b |> s
    ByteString s -> if "</" `B.isInfixOf` s then b else b |> decodeUtf8 s
    s            -> choice s b
choice (AppendChoiceString x y) b = choice y (choice x b)
choice EmptyChoiceString        b = b

-- | Write text with the five markup characters escaped, copying the stretches
-- in between as they are.
escape :: Text -> Buffer %1 -> Buffer
escape t b = case T.break needsEscaping t of
    (plain, rest) -> case T.uncons rest of
        Nothing         -> b |> plain
        Just (c, rest') -> escape rest' (b |> plain |> entity c)

needsEscaping :: Char -> Bool
needsEscaping c = c == '<' || c == '>' || c == '&' || c == '"' || c == '\''
{-# INLINE needsEscaping #-}

entity :: Char -> Text
entity '<' = "&lt;"
entity '>' = "&gt;"
entity '&' = "&amp;"
entity '"' = "&quot;"
entity _   = "&#39;"
