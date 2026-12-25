{- |
Module      : Markup
Description : Reading rendered pages as trees of elements

'parsePage' reads a page as Lucid renders it, and fails if an attribute isn’t quoted or an element isn’t closed in the right place.
It decodes the character references that Lucid writes, so a test compares the text that a holder sees or submits.

'elements' finds the elements of a page by name, 'elementsIn' also returns the ancestors of each, from the innermost to the outermost, and 'withAncestors' does so for every element.
'described' follows the references of an element to the ones that describe it.
-}
module Markup
    ( Node (..)
    , parsePage
    , elements
    , elementsIn
    , withAncestors
    , allElements
    , references
    , described
    , isShown
    , attribute
    , content
    ) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)

data Node = Element Text [(Text, Text)] [Node] | Content Text
    deriving stock (Eq, Show)

-- | The elements and the text of a page after its document type.
parsePage :: ByteString -> [Node]
parsePage html = case Text.stripPrefix "<!DOCTYPE HTML>" (decodeUtf8 html) of
    Just document | (nodes, "") <- parseNodes document -> nodes
    _ -> error "the page has no document type or an end tag without a start tag"

-- | All elements with one of these names, in the order of their start tags.
elements :: [Text] -> [Node] -> [Node]
elements names = map fst . elementsIn names

-- | All elements with one of these names, each with its ancestors.
elementsIn :: [Text] -> [Node] -> [(Node, [Node])]
elementsIn names page = [found | found@(Element name _ _, _) <- withAncestors page, name `elem` names]

-- | All elements, each with its ancestors.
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

-- | The elements of the page that describe this one.
described :: [Node] -> Node -> [Node]
described page node = [element | reference <- references node, element <- allElements page, attribute "id" element == Just reference]

-- | Whether a holder sees the field or button.
isShown :: Node -> Bool
isShown = (/= Just "hidden") . attribute "type"

-- | The value of an attribute, or 'Nothing' if the element doesn’t have it.
attribute :: Text -> Node -> Maybe Text
attribute name = \case
    Element _ attributes _ -> lookup name attributes
    Content _ -> Nothing

-- | The whole text inside a node.
content :: Node -> Text
content = \case
    Element _ _ children -> Text.concat (map content children)
    Content text -> text

------------------------------------------------------------------------
-- Parsing
------------------------------------------------------------------------

-- | The nodes up to the next unmatched end tag, and the rest from there.
parseNodes :: Text -> ([Node], Text)
parseNodes text
    | Text.null text || "</" `Text.isPrefixOf` text = ([], text)
    | Just tag <- Text.stripPrefix "<" text =
        let (node, rest) = parseElement tag
            (nodes, end) = parseNodes rest
         in (node : nodes, end)
    | otherwise =
        let (characters, rest) = Text.breakOn "<" text
            (nodes, end) = parseNodes rest
         in (Content (unescape characters) : nodes, end)

parseElement :: Text -> (Node, Text)
parseElement text
    | name `elem` ["input", "meta", "wbr"] = (Element name attributes [], inside)
    | name == "style" = let (style, rest) = Text.breakOn end inside in (Element name attributes [Content style], afterEnd rest)
    | otherwise = let (children, rest) = parseNodes inside in (Element name attributes children, afterEnd rest)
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
    -- An attribute without a value has an empty one.
    quoted after = case Text.stripPrefix "=\"" after of
        Just value -> Text.drop 1 <$> Text.breakOn "\"" value
        Nothing -> ("", after)

unescape :: Text -> Text
unescape text = foldl' (\result (entity, character) -> Text.replace entity character result) text [("&lt;", "<"), ("&gt;", ">"), ("&quot;", "\""), ("&#39;", "'"), ("&amp;", "&")]
