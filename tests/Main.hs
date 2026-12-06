{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Builder.Linear.Buffer (runBuffer, (|>))
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as TL
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (
    QuickCheckTests (..),
    testProperty,
 )
import Text.Blaze.Internal
import Text.Blaze.Renderer.Linear
import Text.Blaze.Renderer.Text qualified as Blaze
import Text.Blaze.Renderer.Utf8 qualified as Utf8


-- | Markup with a Show instance, for counterexamples.
newtype M = M Markup


instance Show M where
    show (M m) = show (reference m)


instance Arbitrary M where
    arbitrary = M <$> sized (genMarkup . min 6 . (`div` 10))


reference :: Markup -> Text
reference = TL.toStrict . Blaze.renderMarkup


main :: IO ()
main =
    defaultMain $
        testGroup
            "blaze-markup-linear"
            [ localOption (QuickCheckTests 2000) $
                testProperty "renderMarkup equals the Text renderer" $ \(M m) ->
                    renderMarkup m === reference m
            , localOption (QuickCheckTests 500) $
                testProperty "renderMarkupBS is the UTF-8 encoding of renderMarkup" $
                    \(M m) -> renderMarkupBS m === encodeUtf8 (reference m)
            , testProperty "renderMarkupInto appends" $ \(M m1) (M m2) (Txt t) ->
                runBuffer (\b -> renderMarkupInto m2 (renderMarkupInto m1 (b |> t)))
                    === t <> reference m1 <> reference m2
            , testCase "escaping" $
                renderMarkup (p (string "a<b>&\"c'd"))
                    @?= "<p>a&lt;b&gt;&amp;&quot;c&#39;d</p>"
            , testCase "attributes keep their order" $
                renderMarkup
                    ( p
                        ! attribute "id" " id=\"" "x"
                        ! attribute "class" " class=\"" "y<"
                        $ "z"
                    )
                    @?= "<p id=\"x\" class=\"y&lt;\">z</p>"
            , testCase "control characters are kept, unlike the Utf8 renderer" $ do
                let m = p (string "a\ESCb\DELc\NULd")
                renderMarkup m @?= "<p>a\ESCb\DELc\NULd</p>"
                Utf8.renderMarkup m @?= "<p>abcd</p>"
            , testCase "external content containing </ is dropped" $
                renderMarkup (p (Content (External (String "x</script>")) ()))
                    @?= "<p></p>"
            , testCase "invalid UTF-8 in a ByteString throws, as in the Text renderer" $ do
                let m = p (unsafeByteString "ok \xff\xfe")
                linear <- try (evaluate (renderMarkup m))
                blaze <- try (evaluate (reference m))
                case (linear, blaze) of
                    (Left (_ :: SomeException), Left (_ :: SomeException)) -> pure ()
                    _ -> assertFailure "expected both renderers to throw"
            , testCase "long text runs" $ do
                let long = T.replicate 50000 "plain text "
                    m = p (text long) >> p (text (long <> "<" <> long))
                renderMarkup m @?= reference m
            , testCase "large flat document" $ do
                let m = mapM_ (\i -> p (string (show i ++ " & more"))) [1 .. 100000 :: Int]
                renderMarkup m @?= reference m
            , testCase "deeply nested document" $ do
                let m = iterate p "x" !! 20000
                renderMarkup m @?= reference m
            ]


p :: Markup -> Markup
p = Parent "p" "<p" "</p>"


newtype Txt = Txt Text deriving (Show)


instance Arbitrary Txt where
    arbitrary = Txt . T.pack <$> genString


-- | Strings weighted towards characters that matter for escaping, plus
-- control characters and non-ASCII.
genString :: Gen String
genString =
    listOf $
        frequency
            [ (3, elements "<>&\"'")
            , (1, elements "\NUL\ESC\DEL\t\n\r/")
            , (1, elements "éß€😀")
            , (8, arbitraryASCIIChar)
            , (1, arbitraryUnicodeChar)
            ]


genStatic :: Gen StaticString
genStatic = fromString <$> genString


genChoice :: Int -> Gen ChoiceString
genChoice d =
    frequency $
        [ (2, Static <$> genStatic)
        , (3, String <$> genString)
        , (3, Text . T.pack <$> genString)
        , (1, ByteString . encodeUtf8 . T.pack <$> genString)
        , (1, pure EmptyChoiceString)
        , (1, External . String . ("</" ++) <$> genString)
        ]
            ++ if d <= 0
                then []
                else
                    [ (1, PreEscaped <$> genChoice (d - 1))
                    , (1, External <$> genChoice (d - 1))
                    , (1, AppendChoiceString <$> genChoice (d - 1) <*> genChoice (d - 1))
                    ]


genMarkup :: Int -> Gen Markup
genMarkup d =
    frequency $
        [ (3, Content <$> genChoice 2 <*> pure ())
        , (1, Comment <$> genChoice 2 <*> pure ())
        , (1, Leaf <$> genStatic <*> genStatic <*> genStatic <*> pure ())
        , (1, CustomLeaf <$> genChoice 1 <*> arbitrary <*> pure ())
        , (1, pure (Empty ()))
        ]
            ++ if d <= 0
                then []
                else
                    [ (2, Parent <$> genStatic <*> genStatic <*> genStatic <*> sub)
                    , (1, CustomParent <$> genChoice 1 <*> sub)
                    , (3, Append <$> sub <*> sub)
                    , (2, AddAttribute <$> genStatic <*> genStatic <*> genChoice 2 <*> sub)
                    , (1, AddCustomAttribute <$> genChoice 1 <*> genChoice 2 <*> sub)
                    ]
  where
    sub = genMarkup (d - 1)
