{-# LANGUAGE OverloadedStrings #-}

-- | Compare the linear renderer with blaze-markup's Text and Utf8 renderers.
module Main (main) where

import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Test.Tasty.Bench
import Text.Blaze.Html5 (Html, toHtml, toValue, (!))
import qualified Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Renderer.Linear (renderMarkup, renderMarkupBS)
import qualified Text.Blaze.Renderer.Text as BlazeText
import qualified Text.Blaze.Renderer.Utf8 as BlazeUtf8


main :: IO ()
main =
    defaultMain
        [ bgroup
            name
            [ bench "blaze Text, lazy" $ nf (TL.length . BlazeText.renderMarkup) html
            , bench "blaze Text, strict" $ nf (TL.toStrict . BlazeText.renderMarkup) html
            , bench "blaze Utf8, lazy" $ nf (BL.length . BlazeUtf8.renderMarkup) html
            , bench "blaze Utf8, strict" $ nf (BL.toStrict . BlazeUtf8.renderMarkup) html
            , bcompare (target name "blaze Text, strict") $
                bench "linear Text" $
                    nf renderMarkup html
            , bcompare (target name "blaze Utf8, strict") $
                bench "linear ByteString" $
                    nf renderMarkupBS html
            ]
        | (name, html) <- documents
        ]
  where
    target name b = "$NF == \"" ++ b ++ "\" && $(NF-1) == \"" ++ name ++ "\""


documents :: [(String, Html)]
documents =
    [ ("bigTable", bigTable)
    , ("article", article)
    , ("wideTree", wideTree)
    , ("escaping", escaping)
    , ("manyAttributes", manyAttributes)
    , ("deepTree", deepTree)
    ]


-- | A 1000 x 10 table of numbers.
bigTable :: Html
bigTable = H.table $ forM_ [1 .. 1000 :: Int] $ \r ->
    H.tr $ forM_ [1 .. 10 :: Int] $ \c -> H.td (toHtml (r * c))


-- | Prose split into one node per word, the way document converters build it.
article :: Html
article = H.article $ forM_ [1 .. 200 :: Int] $ \i -> do
    H.h2 ! A.id (toValue ("section-" ++ show i)) $ toHtml ("Section " ++ show i)
    forM_ [1 .. 5 :: Int] $ \_ -> H.p $ do
        mapM_ word (T.words lorem)
        H.a ! A.href "https://example.com/?a=1&b=2" $ "a link"
        H.code "x <- f y"
  where
    word w = toHtml w >> toHtml (" " :: T.Text)
    lorem =
        "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do \
        \eiusmod tempor incididunt ut labore et dolore magna aliqua."


-- | Many sibling elements with short text.
wideTree :: Html
wideTree = H.div $ forM_ [1 .. 5000 :: Int] $ \i ->
    H.p ! A.class_ "item" $ toHtml ("Item number " ++ show i)


-- | Text where every few characters need escaping.
escaping :: Html
escaping = H.div $ forM_ [1 .. 5000 :: Int] $ \_ ->
    H.p "if a < b && c > d then \"yes\" else 'no'"


-- | Elements carrying several attributes each.
manyAttributes :: Html
manyAttributes = H.div $ forM_ [1 .. 2000 :: Int] $ \i ->
    H.img
        ! A.src (toValue ("/img/" ++ show i ++ ".png"))
        ! A.alt "picture"
        ! A.width "100"
        ! A.height "80"
        ! A.class_ "thumb"


-- | Elements nested 500 deep.
deepTree :: Html
deepTree = foldr (\i h -> H.div ! A.id (toValue i) $ h) "bottom" [1 .. 500 :: Int]
