module Main (main) where

import Test.Hspec
import Parser (Block(..), parseBlocks, parseInline)
import Renderer (renderBlock, convertDocument)

main :: IO ()
main = hspec $ do
  describe "parseInline" $ do
    it "passes through plain text" $
      parseInline "hello" `shouldBe` "hello"

    it "parses bold text" $
      parseInline "a **bold** b" `shouldBe` "a <strong>bold</strong> b"

    it "parses italic text" $
      parseInline "a *italic* b" `shouldBe` "a <em>italic</em> b"

    it "parses inline code" $
      parseInline "a `code` b" `shouldBe` "a <code>code</code> b"

    it "parses links" $
      parseInline "[click](http://example.com)" `shouldBe` "<a href=\"http://example.com\">click</a>"

    it "parses images with alt" $
      parseInline "![cat](cat.png)" `shouldBe` "<img src=\"cat.png\" alt=\"cat\">"

    it "parses images without alt" $
      parseInline "![](logo.png)" `shouldBe` "<img src=\"logo.png\">"

  describe "parseBlocks" $ do
    it "parses a header" $
      parseBlocks ["# Hello"] `shouldBe` [Header 1 "Hello"]

    it "parses a paragraph" $
      parseBlocks ["some text"] `shouldBe` [Paragraph "some text"]

    it "skips empty lines" $
      parseBlocks ["", "text"] `shouldBe` [Paragraph "text"]

    it "parses unordered list" $
      parseBlocks ["- one", "- two"] `shouldBe` [UnorderedList ["one", "two"]]

    it "parses ordered list" $
      parseBlocks ["1. first", "2. second"] `shouldBe` [OrderedList ["first", "second"]]

    it "parses blockquote" $
      parseBlocks ["> quoted"] `shouldBe` [Blockquote [Paragraph "quoted"]]

  describe "renderBlock" $ do
    it "renders a paragraph" $
      renderBlock (Paragraph "hello") `shouldBe` "<p>hello</p>"

    it "renders a header" $
      renderBlock (Header 2 "title") `shouldBe` "<h2>title</h2>"

  describe "convertDocument" $ do
    it "converts a full document" $
      convertDocument "# Hi\n\nhello\n" `shouldBe` "<h1>Hi</h1>\n<p>hello</p>\n"
