module Renderer (renderBlock, convertDocument) where

import Parser (Block(..), parseBlocks, parseInline)

renderBlock :: Block -> String
renderBlock (Paragraph text) = "<p>" ++ parseInline text ++ "</p>"
renderBlock (Header level text) = "<h" ++ show level ++ ">" ++ parseInline text ++ "</h" ++ show level ++ ">"
renderBlock (UnorderedList items) = "<ul>" ++ concatMap renderListItem items ++ "</ul>"
renderBlock (OrderedList items) = "<ol>" ++ concatMap renderListItem items ++ "</ol>"
renderBlock (Code code) = "<pre><code>" ++ code ++ "</code></pre>"
renderBlock (Blockquote blocks) = "<blockquote>" ++ concatMap renderBlock blocks ++ "</blockquote>"

renderListItem :: String -> String
renderListItem item = "<li>" ++ parseInline item ++ "</li>"

convertDocument :: String -> String
convertDocument = unlines . map renderBlock . parseBlocks . lines