{- |
Module      : Eselsohr.Web.Upload
Description : The file in a submitted form

A browser sends a file as @multipart/form-data@, whose parts lie between lines with a boundary that the header names.
The form for an import has one field, so 'uploadedFile' accepts exactly one part, and needs no parser for several.
See <https://www.rfc-editor.org/rfc/rfc7578>.
-}
module Eselsohr.Web.Upload (uploadedFile) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (toLower)

-- | The content of the field with this name, which has to be the only one, given the header with the type of the body.
uploadedFile :: ByteString -> ByteString -> ByteString -> Maybe ByteString
uploadedFile name contentType body = do
    boundary <- ("--" <>) <$> boundaryOf contentType
    part <- ByteString.stripPrefix (boundary <> "\r\n") body
    let (fields, rest) = ByteString.breakSubstring "\r\n\r\n" part
    guard ((" name=\"" <> name <> "\"") `ByteString.isInfixOf` fields)
    let (content, end) = ByteString.breakSubstring ("\r\n" <> boundary) (ByteString.drop 4 rest)
    guard (end == "\r\n" <> boundary <> "--\r\n")
    pure content

boundaryOf :: ByteString -> Maybe ByteString
boundaryOf contentType = do
    let (kind, parameters) = Char8.break (== ';') contentType
    guard (Char8.map toLower (Char8.strip kind) == "multipart/form-data")
    let (before, parameter) = ByteString.breakSubstring "boundary=" (Char8.map toLower parameters)
        value = Char8.takeWhile (/= ';') (ByteString.drop (ByteString.length before + ByteString.length "boundary=") parameters)
        boundary = Char8.filter (/= '"') (Char8.strip value)
    guard (not (ByteString.null parameter) && not (ByteString.null boundary) && ByteString.length boundary <= 70)
    pure boundary
