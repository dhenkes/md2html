module Parser (Block(..), parseBlocks, parseInline) where

import Data.Char (isDigit)

data Block
  = Paragraph String
  | Header Int String
  | UnorderedList [String]
  | OrderedList [String]
  | Code String
  | Blockquote [Block]
  deriving (Show, Eq)

countHashes :: String -> Int
countHashes ('#' : rest) = 1 + countHashes rest
countHashes _ = 0

isParaLine :: String -> Bool
isParaLine ('>' : ' ' : _) = False
isParaLine ('-' : _) = False
isParaLine ('#' : _) = False
isParaLine ('`' : '`' : '`' : []) = False
isParaLine "" = False
isParaLine line = not (isOrderedListLine line)

isUnorderedListLine :: String -> Bool
isUnorderedListLine ('-' : _) = True
isUnorderedListLine _ = False

isOrderedListLine :: String -> Bool
isOrderedListLine line =
  let (digits, rest) = span isDigit line
  in case rest of
       ('.' : ' ' : _) -> digits /= ""
       _               -> False

isCodeLine :: String -> Bool
isCodeLine ('`' : '`' : '`' : []) = False
isCodeLine _ = True

isBlockquoteLine :: String -> Bool
isBlockquoteLine ('>' : ' ' : _) = True
isBlockquoteLine _ = False

parseBlocks :: [String] -> [Block]
parseBlocks [] = []
parseBlocks (line@('#' : _) : rest) =
  let n = countHashes line
  in Header n (drop (n + 1) line) : parseBlocks rest
parseBlocks ("" : rest) = parseBlocks rest
parseBlocks (line@('-' : _) : rest) =
  let (listLines, rest') = span isUnorderedListLine (line : rest)
  in UnorderedList (map (drop 2) listLines) : parseBlocks rest'
parseBlocks (('`' : '`' : '`' : _) : rest) =
  let (codeLines, rest') = span isCodeLine rest
  in Code (unlines codeLines) : parseBlocks (drop 1 rest')
parseBlocks (line : rest)
  | isOrderedListLine line =
    let (listLines, rest') = span isOrderedListLine (line : rest)
        stripNumber li = drop 2 (snd (span isDigit li))
    in OrderedList (map stripNumber listLines) : parseBlocks rest'
  | isBlockquoteLine line =
    let (quoteLines, rest') = span isBlockquoteLine (line : rest)
    in Blockquote (parseBlocks (map (drop 2) quoteLines)) : parseBlocks rest'
  | otherwise =
    let (paraLines, rest') = span isParaLine (line : rest)
    in Paragraph (unwords paraLines) : parseBlocks rest'

parseInline :: String -> String
parseInline "" = ""
parseInline ('*' : '*' : rest) =
  let (boldText, rest') = span (/= '*') rest
  in "<strong>" ++ boldText ++ "</strong>" ++ parseInline (drop 2 rest')
parseInline ('*' : rest) =
  let (italicText, rest') = span (/= '*') rest
  in "<em>" ++ italicText ++ "</em>" ++ parseInline (drop 1 rest')
parseInline ('`' : rest) =
  let (codeText, rest') = span (/= '`') rest
  in "<code>" ++ codeText ++ "</code>" ++ parseInline (drop 1 rest')
parseInline ('!' : '[' : rest) =
  let (alt, rest') = span (/= ']') rest
      (url, rest'') = span (/= ')') (drop 2 rest')
      altAttr = if alt == "" then "" else " alt=\"" ++ alt ++ "\""
  in "<img src=\"" ++ url ++ "\"" ++ altAttr ++ ">" ++ parseInline (drop 1 rest'')
parseInline ('[' : rest) =
  let (text, rest') = span (/= ']') rest
      (url, rest'') = span (/= ')') (drop 2 rest')
  in "<a href=\"" ++ url ++ "\">" ++ text ++ "</a>" ++ parseInline (drop 1 rest'')
parseInline (c : rest) = c : parseInline rest