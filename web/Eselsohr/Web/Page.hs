{- |
Module      : Eselsohr.Web.Page
Description : The page of a presented bearer

'renderBearerPage' shows only what the grant permits, as "Eselsohr.Web.Offer" decides, and builds every address except the URLs of articles from the presented bearer, the t'View', and identifiers.
With DeleteArticles but without ReadArticles, a grant limited to one article sees only a form to delete it, while one for the whole collection sees none, because its page can’t name an article.

Titles, URLs, tags, and submitted values are escaped text.
The effect of characters that reverse the direction ends only with a block, so each title has one of its own, and the stylesheet turns the @bdi@ element of each tag and of the searched text into one.

The action of each form that posts contains the view as its query, so that the response shows the same list and page number again.
Its fragment names the article at which the holder continues, because browsers keep it when a redirect has none.
This is the article of the form or, if the submission removes it from the list, its neighbor as 'withNeighbors' defines it.
The add form has no fragment, since a new article is the first of the list.

Every control in the list refers to the title of its article, because its own text is the same for each of them.

After a stale edit, the form carries the stored revision, so submitting it again replaces what the page now shows.
After an invalid title or invalid tags, it keeps the submitted revision, so an article that changed in the meantime still conflicts.
-}
module Eselsohr.Web.Page
    ( Readable (..)
    , PageExtras (..)
    , plainPage
    , renderBearerPage
    , listAddress
    , returnAddress
    ) where

import Control.Monad (forM_, unless, when, zipWithM_)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (defaultTimeLocale, formatTime)
import Eselsohr.Article (Article (..), ArticleState (..), Tag, renderTag, renderTags, renderTitle, tagList)
import Eselsohr.Capability (Permission (..), Scope (..))
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (Filter (..), Limits (..), Listing (..), Sizes (..), View (..), listingPages, noLimits, renderSearchText, withNeighbors)
import Eselsohr.Store (DescribedGrant (..), GrantView (..), Revised (..))
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), emptyAddInput, rejectedArticle, renderEdition, submittedText)
import Eselsohr.Web.Html (ariaLabel, describedBy, document, invalidValue, pageLinks, pageTitle, unknownLanguage)
import Eselsohr.Web.Offer
import Eselsohr.Web.View (renderView, viewFields)
import Eselsohr.Web.Wording (additionsLeft, expiration)
import Eselsohr.WebUrl (renderWebUrl, urlHost)
import Lucid
import Lucid.Base (makeAttribute)
import Numeric.Natural (Natural)

data Readable
    = -- | The grant has no ReadArticles.
      NothingReadable
    | ReadableCollection (Listing (Revised Article))
    | ReadableArticle (Maybe (Revised Article))

-- | Whether the title of a new article may stay empty, and what a submission led to: the notice about an addition or an opened link, or the values that were not applied.
data PageExtras = PageExtras
    { extrasTitleOptional :: Bool
    , extrasSubmitted :: Bool
    , extrasOpened :: Bool
    , extrasInput :: AddInput
    , extrasRejected :: Maybe RejectedEdit
    , extrasLink :: Maybe LinkProblem
    }

plainPage :: PageExtras
plainPage = PageExtras False False False emptyAddInput Nothing Nothing

renderBearerPage :: Text -> PageExtras -> DescribedGrant -> Readable -> LazyByteString
renderBearerPage presented extras (DescribedGrant instant view) readable = renderBS . document title heading $ do
    when (extrasSubmitted extras) $ p_ [class_ "notice"] (if canRead then "Your article was added." else "Your article was added, unless the collection already contained its URL. This link doesn’t show the articles.")
    -- A bookmark can contain the address with this notice, so it is also true later.
    when (extrasOpened extras) $ p_ [class_ "notice"] "Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."
    when missing $ p_ [class_ "error"] "The article you edited no longer exists."
    mapM_ (p_ [class_ "error"] . linkProblemText) (extrasLink extras)
    mapM_ (staleState presented (listingView <$> listing)) stale
    mapM_ (\deadline -> p_ [class_ "quiet"] ("This link " <> toHtml (expiration instant deadline) <> ".")) (viewExpiresAt view)
    when mayAdd $
        if isUsedUp view
            then usedUpLink (extrasInput extras)
            else addForm presented (extrasTitleOptional extras) (viewAdditionsLeft view) (extrasInput extras) listing
    when (mayShare view (ownScope view)) . div_ [class_ "actions"] $ do
        shareButton presented view (listingView <$> listing)
        -- A grant without the button needs no list, because it can create no links, or only for articles that this page doesn’t show.
        when (mayInspectLinks view) (a_ [href_ ("/b/" <> presented <> "/links")] "Created links")
    case readable of
        ReadableCollection shown -> do
            collectionList presented (extrasRejected extras) view shown
            when (mayDeleteCollection view) (div_ [class_ "actions"] (a_ [href_ ("/b/" <> presented <> "/delete-collection")] "Delete this collection"))
        ReadableArticle _ -> articleList presented (extrasRejected extras) view (map (noPlaces,) articles)
        NothingReadable -> case viewScope view of
            OneArticle _ identifier | mayDeleteArticle view identifier -> unseenArticle presented identifier
            _ -> unless mayAdd (p_ "This link offers no actions on this page.")
  where
    canRead = ReadArticles `Set.member` viewPermissions view
    mayAdd = mayAddArticles view
    listing = case readable of
        ReadableCollection shown -> Just shown
        _ -> Nothing
    articles = case readable of
        NothingReadable -> []
        ReadableCollection shown -> listingArticles shown
        ReadableArticle article -> toList article
    stale = [article | Just (StaleState identifier) <- [extrasRejected extras], Revised article _ <- articles, articleId article == identifier]
    -- The listing for a rejected edit is the page of its article, unless this no longer exists.
    missing = any (\rejected -> not (any (concerns rejected) articles)) (extrasRejected extras)
    unsaved = isJust (extrasRejected extras) || isJust (extrasLink extras) || not (null (inputProblems (extrasInput extras)))
    heading = if coversCollection view then "Collection" else "Article"
    title = (if unsaved then "Not saved: " else "") <> maybe heading listTitle listing

linkProblemText :: LinkProblem -> Html ()
linkProblemText = \case
    LinkArticleGone -> "The article for the new link no longer exists, so no link was created."
    NoPlaceForLink -> "This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."

------------------------------------------------------------------------
-- Sharing
------------------------------------------------------------------------

-- | The form for all buttons that open the page with the forms for links, because a link at each article would repeat the bearer.
shareButton :: Text -> GrantView -> Maybe View -> Html ()
shareButton presented view listed = form_ [id_ "share", method_ "get", action_ ("/b/" <> presented <> "/link")] $ do
    mapM_ hiddenView listed
    button_ (if coversCollection view then "Share this collection" else "Share this article")

hiddenView :: View -> Html ()
hiddenView view = forM_ (viewFields view) $ \(name, value) -> input_ [type_ "hidden", name_ name, value_ value]

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | The add form, folded unless it has a message or the holder sees no articles in the collection.
addForm :: Text -> Bool -> Maybe Natural -> AddInput -> Maybe (Listing (Revised Article)) -> Html ()
addForm presented titleOptional remaining input listing
    | maybe 0 listingTotal listing == 0 = section_ $ do
        h2_ "Add an article"
        form
    | otherwise = details_ [open_ "" | not (null (inputProblems input))] $ do
        summary_ "Add an article"
        form
  where
    form = form_ [method_ "post", action_ ("/b/" <> presented <> "/add" <> foldMap (renderView . listingView) listing)] $ do
        when (FullCollection `elem` inputProblems input) $ p_ [class_ "error"] (problemText FullCollection)
        mapM_ (p_ [id_ "additions-left"] . toHtml . additionsLeft) remaining
        field "url-problem" [InvalidUrl, StoredUrl] ["additions-left" | isJust remaining] "URL" [type_ "url", name_ "url", required_ "", maxlength_ "8192", value_ (inputUrl input)]
        if titleOptional
            then do
                field "title-problem" [InvalidTitle] ["title-hint"] "Title (optional)" title
                p_ [id_ "title-hint", class_ "quiet"] "Leave this empty to use the title of the web page, which can take a few seconds to find. If there is none, the title is the URL."
            else field "title-problem" [InvalidTitle] [] "Title" (required_ "" : title)
        button_ [class_ "main"] "Add"
    title = titleField (inputTitle input)
    field identifier problems context label attributes =
        let problem = find (`elem` problems) (inputProblems input)
         in textField identifier (message <$> problem) context label (attributes <> [invalidValue | isJust problem])
    message problem = do
        if titleOptional && problem == InvalidTitle
            then "The title can have at most 500 characters once spaces are joined, and no control characters."
            else problemText problem
        when (problem == StoredUrl) (mapM_ (\(place, Revised article _) -> articleLink presented place article) (listing >>= listingFound))

{- | What stands in place of the add form once no addition is left, with a rejected submission, so that the holder doesn’t lose it.
Its texts stand in fields, because they could otherwise pass for text of the page, and someone else can have written them.
-}
usedUpLink :: AddInput -> Html ()
usedUpLink (AddInput url title problems)
    | null problems = p_ (toHtml (additionsLeft 0))
    | otherwise = do
        p_ [class_ "error"] (problemText UsedUpLink)
        submitted "The URL you submitted" url
        submitted "The title you submitted" title
  where
    submitted :: Html () -> Text -> Html ()
    submitted label text = unless (Text.null (Text.strip text)) $ label_ (label >> " " >> input_ ([readonly_ ""] <> unknownLanguage <> [value_ text]))

problemText :: AddProblem -> Html ()
problemText = \case
    InvalidUrl -> "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
    InvalidTitle -> "The title must contain text, at most 500 characters once spaces are joined, and no control characters."
    StoredUrl -> "This collection already contains an article with this URL, so nothing was added. The article keeps its title."
    FullCollection -> "This collection is full, so nothing was added. It accepts articles again once enough others have been deleted."
    UsedUpLink -> "This link can’t add any more articles, so nothing was added now. If you clicked twice, the first click may have added your article. Someone else who has this link may also have used it up. Ask the person who sent you the link whether your article was added."

------------------------------------------------------------------------
-- Listed articles
------------------------------------------------------------------------

collectionList :: Text -> Maybe RejectedEdit -> GrantView -> Listing (Revised Article) -> Html ()
collectionList presented rejected view listing = do
    when (listingTotal listing > 0 || limits /= noLimits) (searchForm presented shown (listingTags listing))
    nav_ [ariaLabel "Lists"] $ do
        listLink OnlyUnread "Unread" (sizeUnread sizes)
        listLink Everything "All" (sizeAll sizes)
    if null (listingArticles listing) && listingTotal listing > 0
        then p_ ((if sizeAll sizes > 0 then "No unread articles" else "No articles") <> (if limits == noLimits then "." else " match your search."))
        else articleList presented rejected view [(places listed neighbor, listed) | (listed, neighbor) <- withNeighbors listing]
    pageLinks "Newer" "Older" (\number -> listAddress presented shown{viewPage = number}) page (listingPages listing)
  where
    shown@(View chosen limits page) = listingView listing
    sizes = listingSizes listing
    -- After a rejected read state, the browser would skip the message at the top of the page if it found the target of the fragment.
    isTarget = case rejected of
        Just (StaleState _) -> False
        _ -> True
    places article neighbor = Places{isTarget, afterEdit = same, afterState = if chosen == OnlyUnread then next else same, afterDeletion = next}
      where
        same = placeOf article
        next = maybe (renderView shown) placeOf neighbor
    placeOf = articlePlace shown . articleId . revisedValue
    listLink list name size =
        a_ (href_ (listAddress presented shown{viewFilter = list, viewPage = 1}) : [makeAttribute "aria-current" "true" | list == chosen]) (name <> " (" <> toHtml (Text.show size) <> ")")

{- | The form that limits both lists, and the limits that are in effect.
When the holder goes back to a page, a browser would show the last input again beside a list with other limits, unless the form has @autocomplete="off"@.
The page also states the limits as text, for browsers that ignore this and for holders who changed a field without sending it.
The form offers the current tag even if it isn’t among the given ones, because it would otherwise choose another limit.
-}
searchForm :: Text -> View -> Set Tag -> Html ()
searchForm presented shown@(View _ limits@(Limits limit text) _) tags = do
    form_ [class_ "search", role_ "search", method_ "get", action_ ("/b/" <> presented), autocomplete_ "off"] $ do
        hiddenView unsearched
        label_ $ do
            "Search titles and URLs "
            input_ ([type_ "search", name_ "search", maxlength_ "100"] <> unknownLanguage <> [value_ (foldMap renderSearchText text)])
        unless (null offered) . label_ $ do
            "Tag "
            select_ [name_ "tag", lang_ ""] $ do
                option_ [value_ "", lang_ "en"] "Any"
                forM_ (Set.toAscList offered) $ \tag ->
                    option_ [selected_ "" | Just tag == limit] (toHtml (renderTag tag))
        button_ "Search"
    unless (limits == noLimits) . div_ [class_ "notice"] $ do
        "Only articles "
        forM_ limit $ \tag -> "with the tag " <> isolated (renderTag tag) <> " "
        when (isJust limit && isJust text) "and "
        forM_ text $ \searched -> "with " <> isolated ("“" <> renderSearchText searched <> "”") <> " in their title or URL "
        "are listed. "
        a_ [href_ (listAddress presented unsearched)] "Clear the search"
  where
    offered = maybe id Set.insert limit tags
    unsearched = shown{viewLimits = noLimits, viewPage = 1}

{- | The name of the selected list with its page and limits.
Only the name of the application follows the tag, because nothing in a title could keep its characters from changing the direction of the text after it.
For the same reason, the searched text can change how the tag is shown.
-}
listTitle :: Listing article -> Text
listTitle listing = pageTitle name page (listingPages listing) <> foldMap ((", search " <>) . renderSearchText) text <> foldMap ((", tag " <>) . renderTag) tag
  where
    View chosen (Limits tag text) page = listingView listing
    name = case chosen of
        OnlyUnread -> "Unread articles"
        Everything -> "All articles"

listAddress :: Text -> View -> Text
listAddress presented view = "/b/" <> presented <> renderView view

-- | The way back to a view and, if it is a list, to the place of this article.
returnAddress :: Text -> View -> GrantView -> Maybe ArticleId -> Text
returnAddress presented listed view = \case
    Just identifier | ReadArticles `Set.member` viewPermissions view && coversCollection view -> "/b/" <> presented <> articlePlace listed identifier
    _ -> listAddress presented listed

articlePlace :: View -> ArticleId -> Text
articlePlace view identifier = renderView view <> "#" <> articleAnchor identifier

-- | The last digits of the identifier, which tell the articles of a page apart and are short, because each article repeats them.
articleAnchor :: ArticleId -> Text
articleAnchor = Text.takeEnd 12 . renderArticleId

articleLink :: Text -> View -> Article -> Html ()
articleLink presented view article = p_ $ a_ (unknownLanguage <> [href_ ("/b/" <> presented <> articlePlace view (articleId article))]) (toHtml (renderTitle (articleTitle article)))

staleState :: Text -> Maybe View -> Article -> Html ()
staleState presented shown article = div_ [class_ "error"] $ do
    "The article below changed after you opened the page, so your last change was not saved. It is now marked as " <> toHtml (Text.toLower (stateText (articleState article))) <> "."
    mapM_ (\view -> articleLink presented view article) shown

-- | Whether the element of an article is the target of its fragment, and the query and the fragment in the action of each of its forms.
data Places = Places
    { isTarget :: Bool
    , afterEdit :: Text
    , afterState :: Text
    , afterDeletion :: Text
    }

noPlaces :: Places
noPlaces = Places False "" "" ""

articleList :: Text -> Maybe RejectedEdit -> GrantView -> [(Places, Revised Article)] -> Html ()
articleList presented rejected view = \case
    [] -> p_ "No articles yet."
    articles -> ul_ (zipWithM_ item [1 :: Int ..] articles)
  where
    item number (places, listed) = articleItem presented places (rejectedInput listed) view ("t" <> Text.show number) listed
    rejectedInput listed = case rejected of
        Just (RejectedInput input problem) | editedArticle input == articleId (revisedValue listed) -> Just (input, problem)
        _ -> Nothing

-- | Each tag is in an element with its comma, so that the stylesheet can keep both on one line.
tagLine :: [Tag] -> Html ()
tagLine = \case
    [] -> mempty
    [tag] -> isolated (renderTag tag)
    tag : others -> span_ (isolated (renderTag tag) <> ",") <> " " <> tagLine others

isolated :: Text -> Html ()
isolated text = term "bdi" [lang_ ""] (toHtml text)

concerns :: RejectedEdit -> Revised Article -> Bool
concerns rejected listed = rejectedArticle rejected == articleId (revisedValue listed)

-- | A listed article, whose title gets the given identifier, which is short because many controls refer to it.
articleItem :: Text -> Places -> Maybe (EditInput, EditProblem) -> GrantView -> Text -> Revised Article -> Html ()
articleItem presented places rejected view heading listed@(Revised article _) = li_ ([id_ (articleAnchor identifier) | isTarget places] <> [class_ "unread" | articleState article == Unread]) $ do
    h2_ $ a_ (id_ heading : unknownLanguage <> [href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer"]) (toHtml (renderTitle (articleTitle article)))
    p_ [class_ "quiet"] $ do
        toHtml (stateText (articleState article) <> ", " <> urlHost (articleUrl article) <> ", added ")
        time_ (toHtml (formatTime defaultTimeLocale "%Y-%m-%d" (articleCreatedAt article)))
    unless (null tags) . p_ [class_ "quiet tags"] $
        "Tags: " <> tagLine tags

    when (mayChangeReadState view identifier) (stateForm presented (afterState places) heading listed)
    when (coversCollection view && mayShare view (LinkToArticle identifier)) $
        submitButton "article" (renderArticleId identifier) [heading] [form_ "share"] "Share"
    when (mayEdit || mayDelete) . details_ [open_ "" | isJust rejected] $ do
        summary_ (describedBy [heading]) (if mayEdit then "Edit" else "Delete")
        when mayEdit (editForm presented (afterEdit places) rejected view heading listed)
        when mayDelete (deleteForm presented (afterDeletion places) [heading] identifier)
  where
    identifier = articleId article
    tags = tagList (articleTags article)
    mayEdit = mayChangeTitle view identifier || mayChangeTags view identifier
    mayDelete = mayDeleteArticle view identifier

stateText :: ArticleState -> Text
stateText = \case
    Unread -> "Unread"
    Read -> "Read"

stateForm :: Text -> Text -> Text -> Revised Article -> Html ()
stateForm presented place heading (Revised article stored) =
    articleForm presented "state" place (submitButton opposite (renderEdition (articleId article) stored) [heading] [] label)
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

editForm :: Text -> Text -> Maybe (EditInput, EditProblem) -> GrantView -> Text -> Revised Article -> Html ()
editForm presented place rejected view heading (Revised article stored) = articleForm presented "edit" place $ do
    when stale $
        div_ [id_ "stale-edit", class_ "error"] "This article changed after you opened the page, so your edit was not saved. Submit the form again to replace what is shown above with the values below."
    when (mayChangeTitle view identifier) $
        field TitleField "edit-title-problem" (problemText InvalidTitle) "Title" (required_ "" : titleField (text TitleField (renderTitle (articleTitle article))))
    when (mayChangeTags view identifier) $
        field TagsField "edit-tags-problem" "Separate the tags by commas: at most ten, each with at most 50 characters and no control characters." "Tags, separated by commas" (tagsField (text TagsField (renderTags (articleTags article))))
    submitButton "edition" (renderEdition identifier expected) [heading] [class_ "main"] "Save"
  where
    identifier = articleId article
    (stale, expected, invalid) = case rejected of
        Nothing -> (False, stored, [])
        Just (_, StaleInput) -> (True, stored, [])
        Just (input, InvalidFields fields) -> (False, editedRevision input, fields)
    text name current = fromMaybe current (rejected >>= submittedText name . fst)
    field name problem message label attributes =
        let isInvalid = name `elem` invalid
         in textField problem (if isInvalid then Just message else Nothing) (["stale-edit" | stale] <> [heading]) label (attributes <> [invalidValue | isInvalid])

------------------------------------------------------------------------
-- Forms of one article
------------------------------------------------------------------------

unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle presented identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm presented (afterDeletion noPlaces) [] identifier

-- | The checkbox has no name, so only the browser asks for this confirmation.
deleteForm :: Text -> Text -> [Text] -> ArticleId -> Html ()
deleteForm presented place context identifier = articleForm presented "delete" place $ do
    label_ $ do
        input_ ([type_ "checkbox", required_ ""] <> describedBy context)
        " Delete this article permanently"
    submitButton "article" (renderArticleId identifier) context [] "Delete"

-- | A form that posts to an action of the bearer, and whose 'submitButton' names the article.
articleForm :: Text -> Text -> Text -> Html () -> Html ()
articleForm presented verb place = form_ [class_ verb, method_ "post", action_ ("/b/" <> presented <> "/" <> verb <> place)]

-- | A button that sends a field with this name and value, and refers to the elements with these identifiers.
submitButton :: Text -> Text -> [Text] -> [Attribute] -> Html () -> Html ()
submitButton name value context attributes = button_ (attributes <> [name_ name, value_ value] <> describedBy context)

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

-- | A text field with the message about its submitted value, which gets the first identifier, and with references to it and to the other identifiers.
textField :: Text -> Maybe (Html ()) -> [Text] -> Html () -> [Attribute] -> Html ()
textField problem message context label attributes = do
    mapM_ (div_ [id_ problem, class_ "error"]) message
    label_ $ do
        label
        " "
        input_ (attributes <> describedBy ([problem | isJust message] <> context))

titleField :: Text -> [Attribute]
titleField title = [name_ "title"] <> unknownLanguage <> [maxlength_ "4096", value_ title]

-- | Without @maxlength@, because every article would repeat it for a text that hardly anyone pastes.
tagsField :: Text -> [Attribute]
tagsField tags = [name_ "tags"] <> unknownLanguage <> [value_ tags]
