{- |
Module      : TransferTests
Description : Tests of the import and the export of bookmark files

The tests of the pages and of the uploaded file are pure, and the other ones use real collections.
The last group shares the places for imports and exports between requests, and holds some of these by letting them wait for their file.
-}
module TransferTests (transferTests) where

import Assertions (gives, valid)
import Control.Concurrent (forkFinally, forkIO, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Exception (ErrorCall (..), throwIO, try)
import Control.Monad (forM_, void, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Either (partitionEithers)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust, mapMaybe)
import Data.Text qualified as Text
import Eselsohr.Article (ArticleState (..), setReadState)
import Eselsohr.BookmarkFile (FileError (..), readBookmarkFile)
import Eselsohr.Capability (Permission (..))
import Eselsohr.Store.Runtime.Host (CollectionHost (..))
import Eselsohr.Web.Answer (importLimit)
import Eselsohr.Web.ImportPage
import Eselsohr.Web.Transfers (Transfers, newTransfers)
import Eselsohr.Web.Upload (uploadedFile)
import Faults
import Holders
import Markup
import Network.HTTP.Types (statusCode)
import Network.Wai (Request, RequestBodyLength (..), requestBodyLength, requestHeaders, responseStatus, setRequestBodyChunks)
import Network.Wai.Internal (ResponseReceived (..))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import WebFixtures
import Prelude hiding (until)

transferTests :: TestTree
transferTests = testGroup "Import and export" [uploadTests, renderedTests, holderTests, importTests, exportTests, placeTests]

uploadTests :: TestTree
uploadTests =
    testGroup
        "Uploaded file"
        [ testCase "the content of the only field is found, whatever it contains" $
            uploadedFile "file" uploadType . uploadOf
                `gives` [(file, Just file) | file <- ["", "Text", "\r\n", "\r\n\r\n--", "\r\n--other--\r\n", ByteString.pack [0 .. 255]]]
        , testCase "a header names the boundary in several ways" $
            (\header -> uploadedFile "file" header "--A b\r\nContent-Disposition: form-data; name=\"file\"\r\n\r\nText\r\n--A b--\r\n")
                `gives` ( [(header, Just "Text") | header <- ["multipart/form-data; boundary=\"A b\"", "Multipart/Form-Data;charset=utf-8;BOUNDARY=\"A b\"", "multipart/form-data; boundary=\"A b\"; charset=utf-8"]]
                            <> [(header, Nothing) | header <- ["", "multipart/form-data", "multipart/form-data; boundary=", "multipart/form-data; boundary=\"\"", "multipart/form-data; boundary=\"a b\"", "text/html; boundary=\"A b\"", "application/x-www-form-urlencoded"]]
                        )
        , testCase "anything but one complete part for this field is refused" $
            uploadedFile "file" "multipart/form-data; boundary=A"
                `gives` [ (body, Nothing)
                        | body <-
                            [ ""
                            , "--A--\r\n"
                            , "file=Text"
                            , "--A\r\n\r\nText\r\n--A--\r\n"
                            , part "other" <> "--A--\r\n"
                            , part "file" <> part "file" <> "--A--\r\n"
                            , part "file"
                            , part "file" <> "--A"
                            , part "file" <> "--A--\r\nMore"
                            , "\r\n" <> part "file" <> "--A--\r\n"
                            , "--A\r\nContent-Disposition: form-data; name=\"file\"\r\nText\r\n--A--\r\n"
                            ]
                        ]
        , testCase "a boundary with more than 70 characters is refused" $
            (\size -> uploadedFile "file" ("multipart/form-data; boundary=" <> Char8.replicate size 'A') ("--" <> Char8.replicate size 'A' <> ByteString.drop 3 (part "file") <> "--" <> Char8.replicate size 'A' <> "--\r\n"))
                `gives` [(70, Just "Text"), (71, Nothing)]
        ]
  where
    part name = "--A\r\nContent-Disposition: form-data; name=\"" <> name <> "\"\r\n\r\nText\r\n"

renderedTests :: TestTree
renderedTests =
    testGroup
        "Pages"
        [ testCase "the form sends one file, whose limits stand at the field" $ do
            let page = rendered (renderImportPage "token" Nothing)
            [(attribute "method" form, attribute "action" form, attribute "enctype" form, contents ["button"] [form]) | form <- elements ["form"] page]
                @?= [(Just "post", Just "/b/token/import", Just "multipart/form-data", ["Import"])]
            [(attribute "type" field, attribute "name" field, isJust (attribute "required" field), isJust (attribute "aria-invalid" field), map content (described page field)) | field <- elements ["input"] page]
                @?= [(Just "file", Just "file", True, False, ["At most 16 MB and 20,000 bookmarks."])]
            [(attribute "href" link, content link) | link <- elements ["a"] page] @?= [(Just "/b/token", "Back to your page")]
            (contents ["title"] page, disconnected page) @?= (["Import bookmarks - Eselsohr"], [])
            length (filter ("folders and descriptions are not" `Text.isInfixOf`) (contents ["p"] page)) @?= 1
        , testCase "a rejected file is named in the title and at the field" $ do
            let problems problem = [content shown | shown <- allElements (rendered (renderImportPage "token" (Just problem))), attribute "class" shown == Just "error"]
                places = " Remove some lines of the file with a text editor, or ask the operator of this server for more places."
            forM_ [UnusableFile OtherFormat, TooFewPlaces 1 0] $ \problem -> do
                let page = rendered (renderImportPage "token" (Just problem))
                contents ["title"] page @?= ["Not imported: Import bookmarks - Eselsohr"]
                [(isJust (attribute "aria-invalid" field), length (described page field)) | field <- elements ["input"] page] @?= [(True, 2)]
            problems
                `gives` [ (UnusableFile OtherFormat, ["Nothing was imported, because this is no file with exported bookmarks. Choose the HTML file that the browser or the bookmark manager exports, not a backup or the page of a website."])
                        , (UnusableFile NoBookmarks, ["Nothing was imported, because the file contains no bookmarks."])
                        , (UnusableFile TooManyBookmarks, ["Nothing was imported, because the file contains more than 20,000 bookmarks. Remove some lines of the file with a text editor."])
                        , (TooFewPlaces 1 0, ["Nothing was imported, because the file contains 1 new article, but the collection has no free places." <> places])
                        , (TooFewPlaces 3 1, ["Nothing was imported, because the file contains 3 new articles, but the collection has only 1 free place." <> places])
                        , (TooFewPlaces 5000 2, ["Nothing was imported, because the file contains 5000 new articles, but the collection has only 2 free places." <> places])
                        ]
        , testCase "the report counts the articles and names what got lost" $ do
            let link url attributes title = "<A HREF=\"" <> url <> "\"" <> attributes <> ">" <> title <> "</A>\n"
            reported 0 (link "https://example.com/" " ADD_DATE=1" "One") @?= (["1 article was added."], [])
            reported 0 (link "https://example.com/1" " ADD_DATE=1" "One" <> link "https://example.com/2" "" "Two") @?= (["2 articles were added.", "The list sorts them by the time of their bookmarks, so older ones are further down."], [])
            reported 1 (link "https://example.com/" "" "One" <> link "https://example.com/" "" "One") @?= (["1 article was added.", "1 bookmark was" <> known], [])
            reported 2 (link "https://example.com/" "" "One" <> link "https://example.com/" "" "One") @?= (["No articles were added.", "2 bookmarks were" <> known], [])
            reported 0 (link "about:config" "" "A <b>" <> link "HTTP://nas:5000/" "" "NAS" <> link "/page" "" "" <> "<A HREF=\"https://example.com/>Broken</A>\n")
                @?= ( ["No articles were added.", "2 bookmarks were left out, because of a broken entry, or an address with a port, a user name, or something else that Eselsohr doesn’t store:", "2 bookmarks were left out, because of an address that doesn’t begin with http or https:"]
                    , ["NAS, HTTP://nas:5000/ (line 2)", "(line 4)", "A <b>, about:config (line 1)", "/page (line 3)"]
                    )
            reported 0 (link "https://example.com/1" "" (Char8.replicate 501 'a') <> link "https://example.com/2" " TAGS=\"\xff\"" "Two" <> link "https://example.com/3" " TAGS=\"\xff\"" "\xff")
                @?= ( ["3 articles were added.", "2 articles were added with another title, because the one in the file is too long or invalid:", "2 articles were added without some tags, because these are invalid or come after the tenth:"]
                    , [Text.replicate 499 "a" <> "… (line 1)", "https://example.com/3 (line 3)", "Two (line 2)", "https://example.com/3 (line 3)"]
                    )
        , testCase "the report names at most 50 bookmarks for each reason" $ do
            let unusableOnes count = snd (reported 0 (Char8.concat (replicate count "<A HREF=\"about:config\">Title</A>\n")))
                named = ["Title, about:config (line " <> Text.show line <> ")" | line <- [1 .. 50 :: Int]]
            unusableOnes `gives` [(50, named), (51, named <> ["and 1 more"]), (2000, named <> ["and 1950 more"])]
        ]
  where
    rendered = parsePage . LazyByteString.toStrict
    known = " left out, because the collection or an earlier line of the file already contained the URL."
    -- The paragraphs and the entries for a file of which the last bookmarks were stored or repeated.
    reported stored file =
        let (broken, usable) = partitionEithers (valid (readBookmarkFile (bookmarkFile file)))
            page = rendered (renderReport "token" (ImportReport broken (length usable) (take (length usable - stored) usable)))
         in (contents ["p"] page, contents ["li"] page)

holderTests :: TestTree
holderTests =
    testGroup
        "Holders"
        [ testCase "whoever may store everything finds the form, and whoever reads the collection the export" . withOwner $ \owner -> do
            store owner (map numberedArticle [1, 2])
            let importer = [ReadArticles, AddArticles, ChangeTags, ChangeReadState]
            forM_
                [ (permitting everything, True, True)
                , (permitting importer, True, True)
                , (permitting [ReadArticles], False, True)
                , (permitting (allBut [AddArticles]), False, True)
                , (permitting (allBut [ChangeTags]), False, True)
                , (permitting (allBut [ChangeReadState]), False, True)
                , (permitting (allBut [ReadArticles]), False, False)
                , (permitting [AddArticles], False, False)
                , ((permitting importer){additionsLeft = Just 5}, False, True)
                , ((permitting everything){onlyFor = Just (numberedArticle 1)}, False, False)
                ]
                $ \(link, mayImport, mayExport) -> do
                    holder <- addLink owner link
                    own <- open holder
                    offered own @?= ["/import" | mayImport] <> ["/export" | mayExport]
                    form <- openAt holder "/import"
                    if mayImport then form `contains` ["Bookmark file"] else assertSameResponse own form
                    file <- openAt holder "/export"
                    if mayExport then file `contains` ["Article 1</A>", "Article 2</A>"] else assertSameResponse own file
                    if mayImport
                        then unchanged owner (upload holder "<A HREF=\"https://example.com/1\">New</A>") >>= (`contains` ["No articles were added."])
                        else unchanged owner . forM_ ["<A HREF=\"https://example.com/1\">New</A>", ""] $ upload holder >=> assertDenied
        , testCase "an empty collection offers only the import" . withOwner $ \owner -> do
            open owner >>= (@?= ["/import"]) . offered
            openAt owner "/export" >>= assertStatus 200
        , testCase "an unopened link only offers its opening" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            recipient <- addLink owner (unopened (permitting everything))
            forM_ ["/import", "/export"] $ openAt recipient >=> (`contains` ["Open the link"])
            unchanged owner (upload recipient "<A HREF=\"https://example.com/\">New</A>" >>= assertDenied)
        ]
  where
    offered = filter (`elem` ["/import", "/export"]) . map (Text.dropWhile (/= '/') . Text.drop 3) . mapMaybe (attribute "href") . elements ["a"] . pageOf

importTests :: TestTree
importTests =
    testGroup
        "Import"
        [ testCase "an export gives the same articles in another collection" . withOwner $ \owner -> do
            store owner [tagged "food & drink, haskell" (article 3 "\"Fish\" & <b>chips</b></A><A HREF=\"https://evil.example/\">"), setReadState Read (article 2 "Größe"), article 1 "First"]
            neighbor <- anotherOwner owner
            file <- exchangeBody <$> openAt owner "/export"
            uploadFile neighbor file >>= (`contains` ["3 articles were added."])
            openAt neighbor "/export" >>= (@?= file) . exchangeBody
            unchanged neighbor (uploadFile neighbor file) >>= (`contains` ["No articles were added.", "3 bookmarks were left out"])
        , testCase "a file that can’t be imported changes nothing" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            let holder = owner{hostOf = (hostOf owner){hostQuota = 3}}
                link number = "<A HREF=\"https://example.com/" <> number <> "\">New</A>"
            unchanged owner . forM_ [("", 422, "this is no file"), (link "2", 422, "this is no file"), (bookmarkFile "", 422, "the file contains no bookmarks."), (bookmarkFile (Char8.concat (replicate 20001 (link "2"))), 422, "the file contains more than"), (bookmarkFile (foldMap link ["1", "2", "3", "4"]), 409, "the file contains 3 new articles")] $ \(file, status, reason) ->
                uploadFile holder file >>= \response -> assertStatus status response >> response `contains` ["Nothing was imported, because " <> reason]
            upload holder (foldMap link ["1", "2", "3"]) >>= (`contains` ["2 articles were added."])
        , testCase "a request without one complete file changes nothing" . withOwner $ \owner -> do
            request <- uploadTo owner "<A HREF=\"https://example.com/\">New</A>"
            unchanged owner . forM_ [(request{requestHeaders = []}, 400), (request{requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")]}, 400), (request{requestBodyLength = ChunkedBody}, 411), (request{requestBodyLength = KnownLength (importLimit + 1)}, 413), (request{requestBodyLength = KnownLength importLimit}, 400), (request{requestBodyLength = KnownLength 5}, 400)] $ \(changed, status) ->
                respond owner changed >>= assertStatus status
        , testCase "nobody makes the server keep a file that the link can’t import, whose rest is discarded after the response" . withOwner $ \owner -> do
            expired <- addLink owner (permitting everything){until = day 0}
            reader <- addLink owner (permitting [ReadArticles])
            forM_ [stranger owner, expired, reader] $ \holder -> do
                remaining <- newIORef (5 :: Int)
                let next = atomicModifyIORef' remaining (\parts -> (max 0 (parts - 1), if parts > 0 then "part" else ""))
                request <- setRequestBodyChunks next <$> uploadTo holder ""
                _ <- serverOf owner request{requestBodyLength = KnownLength importLimit} $ \response -> do
                    statusCode (responseStatus response) @?= 404
                    readIORef remaining >>= (@?= 5)
                    pure ResponseReceived
                readIORef remaining >>= (@?= 0)
        , testCase "a failure stores nothing, and is a message for the operator unless the collection is only busy" . withOwner $ \owner -> do
            let new = "<A HREF=\"https://example.com/\">New</A>"
            unchanged owner (holdWriteLock owner (upload owner new)) >>= assertBusy
            damage owner "CREATE TRIGGER rejected BEFORE INSERT ON article BEGIN SELECT RAISE(ABORT, 'rejected'); END"
            unchanged owner (upload owner new) >>= assertStatus 500
            logged owner >>= (@?= [messageAbout owner "is unavailable"])
        ]

exportTests :: TestTree
exportTests =
    testGroup
        "Export"
        [ testCase "a browser saves the file with every article, whatever the address says about the list" . withOwner $ \owner -> do
            store owner (map numberedArticle [1 .. 60])
            file <- openAt owner "/export"
            assertStatus 200 file
            [value | (name, value) <- exchangeHeaders file, name `elem` ["Content-Type", "Content-Disposition"]] @?= ["text/html; charset=utf-8", "attachment; filename=\"bookmarks.html\""]
            map (either (const False) (const True)) (valid (readBookmarkFile (exchangeBody file))) @?= replicate 60 True
            exchangeBody file `assertMissing` Char8.pack (Text.unpack (bearerOf owner))
            forM_ ["?all&page=2", "?search=nothing", "?tag=none"] $ \query -> openAt owner ("/export" <> query) >>= assertSameResponse file
        , testCase "a malformed article prevents the whole export" . withOwner $ \owner -> do
            store owner [numberedArticle 1]
            storeCorrupt owner (numberedArticle 2)
            response <- openAt owner "/export"
            assertStatus 500 response
            response `lacks` ["Article 1"]
            logged owner >>= (@?= [messageAbout owner "has corrupt data"])
        ]

placeTests :: TestTree
placeTests =
    testGroup
        "Places for transfers"
        [ testCase "two run at the same time, one for each collection, and no page waits for them" . withOwner $ \owner -> do
            [second, third] <- mapM (const (anotherOwner owner)) [(), ()]
            transfers <- newTransfers 100000 60000000
            whileUploading transfers owner $ do
                forM_ [upload' owner, export owner] $ \refused -> refused transfers >>= assertBusy
                forM_ ["", "/import", "/links"] $ \page -> requesting transfers owner (requestTo owner page) >>= assertStatus 200
                formTo owner "/add" "url=https%3A%2F%2Fexample.com%2F&title=New" >>= requesting transfers owner >>= assertStatus 303
                -- Without the permission, nobody waits for a place.
                uploadTo (stranger owner) "" >>= requesting transfers owner >>= assertDenied
                export second transfers >>= assertStatus 200
                whileUploading transfers second $ do
                    forM_ [upload' third, export third] $ \refused -> refused transfers >>= assertBusy
                upload' third transfers >>= assertStatus 200
            forM_ [owner, second, third] $ \holder -> export holder transfers >>= assertStatus 200
        , testCase "an export keeps its place until the response is sent" . withOwner $ \owner -> do
            transfers <- newTransfers 10000 60000000
            busy <- newEmptyMVar
            _ <- applicationWith transfers Nothing ignoreMessages (hostOf owner) (requestTo owner "/export") $ \_ -> export owner transfers >>= putMVar busy >> pure ResponseReceived
            takeMVar busy >>= assertBusy
            export owner transfers >>= assertStatus 200
        , testCase "a waiting transfer begins when a place is free, also after a connection that broke" . withOwner $ \owner -> do
            transfers <- newTransfers 5000000 60000000
            broken <- uploadTo owner ""
            arriving <- newEmptyMVar
            let cut = setRequestBodyChunks (putMVar arriving () >> threadDelay 100000 >> throwIO (ErrorCall "closed")) broken
            ended <- newEmptyMVar
            _ <- forkFinally (try @ErrorCall (requesting transfers owner cut)) (putMVar ended)
            takeMVar arriving
            export owner transfers >>= assertStatus 200
            void (takeMVar ended)
        , testCase "a file has limited time to arrive, however many parts it has" . withOwner $ \owner -> do
            transfers <- newTransfers 100000 200000
            request <- uploadTo owner (Char8.replicate 1000 'a')
            unchanged owner . forM_ [threadDelay 50000 >> pure "a", threadDelay 10000000 >> pure "a"] $ \next -> do
                -- The server discards further parts after its response.
                answered <- newEmptyMVar
                _ <- forkIO . void . applicationWith transfers Nothing ignoreMessages (hostOf owner) (setRequestBodyChunks next request) $ \response -> ResponseReceived <$ putMVar answered (statusCode (responseStatus response))
                timeout 2000000 (takeMVar answered) >>= (@?= Just 400)
        ]
  where
    upload' holder transfers = uploadTo holder (bookmarkFile "<A HREF=\"https://example.com/\">New</A>") >>= requesting transfers holder
    export holder transfers = requesting transfers holder (requestTo holder "/export")
    requesting transfers holder = runApplication (applicationWith transfers Nothing ignoreMessages (hostOf holder))

-- | Run an action while the server receives a file of the holder, which it imports afterward.
whileUploading :: Transfers -> Holder -> IO a -> IO a
whileUploading transfers holder action = do
    request <- uploadTo holder file
    [arriving, continued] <- mapM (const newEmptyMVar) [(), ()]
    ended <- newEmptyMVar
    remaining <- newIORef [uploadOf file]
    let next = do
            _ <- tryPutMVar arriving ()
            readMVar continued
            atomicModifyIORef' remaining $ \case
                chunk : rest -> (rest, chunk)
                [] -> ([], "")
    _ <- forkFinally (runApplication (applicationWith transfers Nothing ignoreMessages (hostOf holder)) (setRequestBodyChunks next request)) (putMVar ended)
    timeout 5000000 (takeMVar arriving) >>= assertBool "the server didn’t read the file within five seconds" . isJust
    result <- action
    putMVar continued ()
    takeMVar ended >>= either throwIO (`contains` ["1 article was added."])
    pure result
  where
    file = bookmarkFile "<A HREF=\"https://example.com/new\">New</A>"

upload :: Holder -> ByteString -> IO Exchange
upload holder = uploadFile holder . bookmarkFile

uploadFile :: Holder -> ByteString -> IO Exchange
uploadFile holder = uploadTo holder >=> respond holder

uploadTo :: Holder -> ByteString -> IO Request
uploadTo holder file = (\request -> request{requestHeaders = [("Content-Type", uploadType)]}) <$> formTo holder "/import" (uploadOf file)
