{- |
Module      : Markup
Description : Reading rendered pages and feeds as trees of elements

'parsePage' and 'parseFeed' read what Lucid renders, and fail if an attribute isn’t quoted or an element isn’t closed in the right place.
They decode the character references that Lucid writes, so a test compares the text that a holder sees or submits.
-}
module Markup
    ( Node (..)
    , parsePage
    , parseFeed
    , elements
    , elementsIn
    , withAncestors
    , allElements
    , described
    , disconnected
    , externalLinks
    , isShown
    , attribute
    , content
    , contents
    ) where

import Data.ByteString (ByteString)
import Data.List (nub, (\\))
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)

data Node = Element Text [(Text, Text)] [Node] | Content Text
    deriving stock (Eq, Show)

parsePage :: ByteString -> [Node]
parsePage = parseAfter "<!DOCTYPE HTML>" ["input", "link", "meta"]

parseFeed :: ByteString -> [Node]
parseFeed = parseAfter "<?xml version=\"1.0\" encoding=\"utf-8\"?>" []

-- | Read a document that begins like this and in which the elements with these names have no end tags.
parseAfter :: Text -> [Text] -> ByteString -> [Node]
parseAfter start void markup = case Text.stripPrefix start (decodeUtf8 markup) of
    Just document | (nodes, "") <- parseNodes void document -> nodes
    _ -> error "the document has another start or an end tag without a start tag"

-- | All elements with one of these names, in the order of their start tags.
elements :: [Text] -> [Node] -> [Node]
elements names = map fst . elementsIn names

-- | The same, each with its ancestors, from the innermost to the outermost.
elementsIn :: [Text] -> [Node] -> [(Node, [Node])]
elementsIn names page = [found | found@(Element name _ _, _) <- withAncestors page, name `elem` names]

withAncestors :: [Node] -> [(Node, [Node])]
withAncestors = go []
  where
    go around = concatMap $ \case
        Content _ -> []
        node@(Element _ _ children) -> (node, around) : go (node : around) children

allElements :: [Node] -> [Node]
allElements = map fst . withAncestors

-- | The identifiers of the elements that describe this one.
references :: Node -> [Text]
references = maybe [] Text.words . attribute "aria-describedby"

described :: [Node] -> Node -> [Node]
described page node = [element | reference <- references node, element <- allElements page, attribute "id" element == Just reference]

-- | Every identifier that several elements have, every description, form, and place on the page that an element refers to but that isn’t there, and every shown field without the text of a label.
disconnected :: [Node] -> [(Text, Text)]
disconnected page =
    [("repeated", identifier) | identifier <- identifiers \\ nub identifiers]
        <> [("missing", reference) | element <- allElements page, reference <- maybeToList (attribute "form" element) <> maybeToList (attribute "href" element >>= Text.stripPrefix "#") <> references element, reference `notElem` identifiers]
        <> [("unlabeled", Text.show field) | (field, around) <- elementsIn ["input", "select"] page, isShown field, null [() | Element "label" _ children <- around, not (all (Text.null . Text.strip . content) (filter (`notElem` elements ["select"] children) children))]]
  where
    identifiers = mapMaybe (attribute "id") (allElements page)

-- | The complete addresses that a page links to, each with its relation, which tells browsers what the opened page learns.
externalLinks :: [Node] -> [(Text, Maybe Text)]
externalLinks page = [(address, attribute "rel" link) | link <- elements ["a"] page, Just address <- [attribute "href" link], "://" `Text.isInfixOf` address]

isShown :: Node -> Bool
isShown = (/= Just "hidden") . attribute "type"

attribute :: Text -> Node -> Maybe Text
attribute name = \case
    Element _ attributes _ -> lookup name attributes
    Content _ -> Nothing

content :: Node -> Text
content = \case
    Element _ _ children -> Text.concat (map content children)
    Content text -> text

-- | What each element with one of these names contains.
contents :: [Text] -> [Node] -> [Text]
contents names = map content . elements names

------------------------------------------------------------------------
-- Parsing
------------------------------------------------------------------------

-- | The nodes up to the next unmatched end tag, and the rest from there.
parseNodes :: [Text] -> Text -> ([Node], Text)
parseNodes void text
    | Text.null text || "</" `Text.isPrefixOf` text = ([], text)
    | Just tag <- Text.stripPrefix "<" text =
        let (node, rest) = parseElement void tag
            (nodes, end) = parseNodes void rest
         in (node : nodes, end)
    | otherwise =
        let (characters, rest) = Text.breakOn "<" text
            (nodes, end) = parseNodes void rest
         in (Content (unescape characters) : nodes, end)

parseElement :: [Text] -> Text -> (Node, Text)
parseElement void text
    | name `elem` void = (Element name attributes [], inside)
    | name == "style" = let (style, rest) = Text.breakOn end inside in (Element name attributes [Content style], afterEnd rest)
    | otherwise = let (children, rest) = parseNodes void inside in (Element name attributes children, afterEnd rest)
  where
    (name, start) = Text.span (`notElem` [' ', '>']) text
    (attributes, inside) = parseAttributes start
    end = "</" <> name <> ">"
    afterEnd = fromMaybe (error ("an element without " <> Text.unpack end)) . Text.stripPrefix end

parseAttributes :: Text -> ([(Text, Text)], Text)
parseAttributes text
    | Just rest <- Text.stripPrefix ">" text = ([], rest)
    | Just rest <- Text.stripPrefix " " text
    , (name, after) <- Text.span (`notElem` [' ', '=', '>']) rest
    , (value, next) <- quoted after
    , (attributes, inside) <- parseAttributes next =
        ((name, unescape value) : attributes, inside)
    | otherwise = error ("a malformed start tag at " <> show (Text.take 20 text))
  where
    quoted after = case Text.stripPrefix "=\"" after of
        Just value -> Text.drop 1 <$> Text.breakOn "\"" value
        Nothing -> ("", after)

unescape :: Text -> Text
unescape text = foldl' (\result (entity, character) -> Text.replace entity character result) text [("&lt;", "<"), ("&gt;", ">"), ("&quot;", "\""), ("&#39;", "'"), ("&amp;", "&")]
