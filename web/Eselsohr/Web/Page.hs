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
import Data.Foldable (fold, toList)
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
import Eselsohr.Store (DescribedGrant (..), GrantSummary (..), Revised (..))
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), EditField (..), EditInput (..), EditProblem (..), LinkProblem (..), RejectedEdit (..), emptyAddInput, rejectedArticle, renderEdition, submittedText)
import Eselsohr.Web.Html (ariaLabel, describedBy, document, hiddenField, invalidValue, pageLinks, pageTitle, unknownLanguage)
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
renderBearerPage bearer extras (DescribedGrant instant grant) readable = renderBS . document title heading $ do
    when (extrasSubmitted extras) $ p_ [class_ "notice"] (if canRead then "Your article was added." else "Your article was added, unless the collection already contained its URL. This link doesn’t show the articles.")
    -- A bookmark can contain the address with this notice, so it is also true later.
    when (extrasOpened extras) $ p_ [class_ "notice"] "Keep the address of this page, for example as a bookmark. It works for everyone who has it, but the one-time link no longer does."
    mapM_ (p_ [class_ "error"] . linkProblemText) (extrasLink extras)
    -- The listing for a rejected edit is the page of its article, unless this no longer exists.
    forM_ (extrasRejected extras) $ \rejected -> case (find (concerns rejected) articles, rejected) of
        (Nothing, _) -> p_ [class_ "error"] "The article you edited no longer exists."
        (Just (Revised article _), StaleState _) -> staleState bearer (listingView <$> listing) article
        (Just _, RejectedInput _ _) -> mempty
    mapM_ (\deadline -> p_ [class_ "quiet"] ("This link " <> toHtml (expiration instant deadline) <> ".")) (summaryExpiresAt grant)
    when mayAdd $
        if isUsedUp grant
            then usedUpLink (extrasInput extras)
            else addForm bearer (extrasTitleOptional extras) (summaryAdditionsLeft grant) (extrasInput extras) listing
    when (mayShare grant (ownScope grant)) . div_ [class_ "actions"] $ do
        shareButton bearer grant (listingView <$> listing)
        -- A grant without the button needs no list, because it can create no links, or only for articles that this page doesn’t show.
        when (mayInspectLinks grant) (a_ [href_ ("/b/" <> bearer <> "/links")] "Created links")
    case readable of
        ReadableCollection list -> do
            collectionList bearer (extrasRejected extras) grant list
            when (mayDeleteCollection grant) (div_ [class_ "actions"] (a_ [href_ ("/b/" <> bearer <> "/delete-collection")] "Delete this collection"))
        ReadableArticle _ -> articleList (extrasRejected extras) grant (map (formsOn bearer,) articles)
        NothingReadable -> case summaryScope grant of
            OneArticle _ identifier | mayDeleteArticle grant identifier -> unseenArticle bearer identifier
            _ -> unless mayAdd (p_ "This link offers no actions on this page.")
  where
    canRead = ReadArticles `Set.member` summaryPermissions grant
    mayAdd = mayAddArticles grant
    listing = case readable of
        ReadableCollection list -> Just list
        _ -> Nothing
    articles = case readable of
        NothingReadable -> []
        ReadableCollection list -> listingArticles list
        ReadableArticle article -> toList article
    unsaved = isJust (extrasRejected extras) || isJust (extrasLink extras) || not (null (inputProblems (extrasInput extras)))
    heading = if coversCollection grant then "Collection" else "Article"
    title = (if unsaved then "Not saved: " else "") <> maybe heading listTitle listing

linkProblemText :: LinkProblem -> Html ()
linkProblemText = \case
    LinkArticleGone -> "The article for the new link no longer exists, so no link was created."
    NoPlaceForLink -> "This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."

------------------------------------------------------------------------
-- Sharing
------------------------------------------------------------------------

-- | The form for all buttons that open the page with the forms for links, because a link at each article would repeat the bearer.
shareButton :: Text -> GrantSummary -> Maybe View -> Html ()
shareButton bearer grant view = form_ [id_ "share", method_ "get", action_ ("/b/" <> bearer <> "/link")] $ do
    mapM_ hiddenView view
    button_ (if coversCollection grant then "Share this collection" else "Share this article")

hiddenView :: View -> Html ()
hiddenView view = forM_ (viewFields view) $ \(name, value) -> hiddenField name (fold value)

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | The add form, folded unless it has a message or the holder sees no articles in the collection.
addForm :: Text -> Bool -> Maybe Natural -> AddInput -> Maybe (Listing (Revised Article)) -> Html ()
addForm bearer titleOptional remaining input listing
    | maybe 0 listingTotal listing == 0 = section_ $ do
        h2_ "Add an article"
        form
    | otherwise = details_ [open_ "" | not (null (inputProblems input))] $ do
        summary_ "Add an article"
        form
  where
    form = form_ [method_ "post", action_ ("/b/" <> bearer <> "/add" <> foldMap (renderView . listingView) listing)] $ do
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
    field identifier problems = textField identifier (message <$> find (`elem` problems) (inputProblems input))
    message problem = do
        if titleOptional && problem == InvalidTitle
            then "The title can have at most 500 characters once spaces are joined, and no control characters."
            else problemText problem
        when (problem == StoredUrl) (mapM_ (\(place, Revised article _) -> articleLink bearer place article) (listing >>= listingFound))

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

collectionList :: Text -> Maybe RejectedEdit -> GrantSummary -> Listing (Revised Article) -> Html ()
collectionList bearer rejected grant listing = do
    when (listingTotal listing > 0 || limits /= noLimits) (searchForm bearer view (listingTags listing))
    nav_ [ariaLabel "Lists"] $ do
        listLink OnlyUnread "Unread" (sizeUnread sizes)
        listLink Everything "All" (sizeAll sizes)
    if null (listingArticles listing) && listingTotal listing > 0
        then p_ ((if sizeAll sizes > 0 then "No unread articles" else "No articles") <> (if limits == noLimits then "." else " match your search."))
        else articleList rejected grant [(forms listed neighbor, listed) | (listed, neighbor) <- withNeighbors listing]
    pageLinks "Newer" "Older" (\number -> listAddress bearer view{viewPage = number}) page (listingPages listing)
  where
    view@(View chosen limits page) = listingView listing
    sizes = listingSizes listing
    -- After a rejected read state, the browser would skip the message at the top of the page if it found the target of the fragment.
    isTarget = case rejected of
        Just (StaleState _) -> False
        _ -> True
    forms article neighbor =
        Forms
            { isTarget
            , editAction = articleAction bearer "edit" same
            , stateAction = articleAction bearer "state" (if chosen == OnlyUnread then next else same)
            , deleteAction = articleAction bearer "delete" next
            }
      where
        same = placeOf article
        next = maybe (renderView view) placeOf neighbor
    placeOf = articlePlace view . articleId . revisedValue
    listLink list name size =
        a_ (href_ (listAddress bearer view{viewFilter = list, viewPage = 1}) : [makeAttribute "aria-current" "true" | list == chosen]) (name <> " (" <> toHtml (Text.show size) <> ")")

{- | The form that limits both lists, and the limits that are in effect.
When the holder goes back to a page, a browser would show the last input again beside a list with other limits, unless the form has @autocomplete="off"@.
The page also states the limits as text, for browsers that ignore this and for holders who changed a field without sending it.
The form offers the current tag even if it isn’t among the given ones, because it would otherwise choose another limit.
-}
searchForm :: Text -> View -> Set Tag -> Html ()
searchForm bearer view@(View _ limits@(Limits tag text) _) tags = do
    form_ [class_ "search", role_ "search", method_ "get", action_ ("/b/" <> bearer), autocomplete_ "off"] $ do
        hiddenView unsearched
        label_ $ do
            "Search titles and URLs "
            input_ ([type_ "search", name_ "search", maxlength_ "100"] <> unknownLanguage <> [value_ (foldMap renderSearchText text)])
        unless (null offered) . label_ $ do
            "Tag "
            select_ [name_ "tag", lang_ ""] $ do
                option_ [value_ "", lang_ "en"] "Any"
                forM_ (Set.toAscList offered) $ \choice ->
                    option_ [selected_ "" | Just choice == tag] (toHtml (renderTag choice))
        button_ "Search"
    unless (limits == noLimits) . div_ [class_ "notice"] $ do
        "Only articles "
        forM_ tag $ \name -> "with the tag " <> isolated (renderTag name) <> " "
        when (isJust tag && isJust text) "and "
        forM_ text $ \searched -> "with " <> isolated ("“" <> renderSearchText searched <> "”") <> " in their title or URL "
        "are listed. "
        a_ [href_ (listAddress bearer unsearched)] "Clear the search"
  where
    offered = maybe id Set.insert tag tags
    unsearched = view{viewLimits = noLimits, viewPage = 1}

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
listAddress bearer view = "/b/" <> bearer <> renderView view

-- | The way back to a view and, if it is a list, to the place of this article.
returnAddress :: Text -> View -> GrantSummary -> Maybe ArticleId -> Text
returnAddress bearer view grant = \case
    Just identifier | ReadArticles `Set.member` summaryPermissions grant && coversCollection grant -> "/b/" <> bearer <> articlePlace view identifier
    _ -> listAddress bearer view

articlePlace :: View -> ArticleId -> Text
articlePlace view identifier = renderView view <> "#" <> articleAnchor identifier

-- | The last digits of the identifier, which tell the articles of a page apart and are short, because each article repeats them.
articleAnchor :: ArticleId -> Text
articleAnchor = Text.takeEnd 12 . renderArticleId

articleLink :: Text -> View -> Article -> Html ()
articleLink bearer view article = p_ $ a_ (unknownLanguage <> [href_ ("/b/" <> bearer <> articlePlace view (articleId article))]) (toHtml (renderTitle (articleTitle article)))

staleState :: Text -> Maybe View -> Article -> Html ()
staleState bearer view article = div_ [class_ "error"] $ do
    "The article below changed after you opened the page, so your last change was not saved. It is now marked as " <> toHtml (Text.toLower (stateText (articleState article))) <> "."
    mapM_ (\list -> articleLink bearer list article) view

-- | Whether the element of an article is the target of its fragment, and the action of each of its forms.
data Forms = Forms
    { isTarget :: Bool
    , editAction :: Text
    , stateAction :: Text
    , deleteAction :: Text
    }

-- | The forms on a page without a list, whose actions have neither a view nor a fragment.
formsOn :: Text -> Forms
formsOn bearer = Forms False (articleAction bearer "edit" "") (articleAction bearer "state" "") (articleAction bearer "delete" "")

-- | The address to which a form of an article posts, with the query and the fragment at which the holder continues.
articleAction :: Text -> Text -> Text -> Text
articleAction bearer verb place = "/b/" <> bearer <> "/" <> verb <> place

articleList :: Maybe RejectedEdit -> GrantSummary -> [(Forms, Revised Article)] -> Html ()
articleList rejected grant = \case
    [] -> p_ "No articles yet."
    articles -> ul_ (zipWithM_ item [1 :: Int ..] articles)
  where
    item number (forms, listed) = articleItem forms (rejectedInput listed) grant ("t" <> Text.show number) listed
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
articleItem :: Forms -> Maybe (EditInput, EditProblem) -> GrantSummary -> Text -> Revised Article -> Html ()
articleItem forms rejected grant heading listed@(Revised article _) = li_ ([id_ (articleAnchor identifier) | isTarget forms] <> [class_ "unread" | articleState article == Unread]) $ do
    h2_ $ a_ (id_ heading : unknownLanguage <> [href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer"]) (toHtml (renderTitle (articleTitle article)))
    p_ [class_ "quiet"] $ do
        toHtml (stateText (articleState article) <> ", " <> urlHost (articleUrl article) <> ", added ")
        time_ (toHtml (formatTime defaultTimeLocale "%Y-%m-%d" (articleCreatedAt article)))
    unless (null tags) . p_ [class_ "quiet tags"] $
        "Tags: " <> tagLine tags

    when (mayChangeReadState grant identifier) (stateForm (stateAction forms) heading listed)
    when (coversCollection grant && mayShare grant (LinkToArticle identifier)) $
        submitButton "article" (renderArticleId identifier) [heading] [form_ "share"] "Share"
    when (mayEdit || mayDelete) . details_ [open_ "" | isJust rejected] $ do
        summary_ (describedBy [heading]) (if mayEdit then "Edit" else "Delete")
        when mayEdit (editForm (editAction forms) rejected grant heading listed)
        when mayDelete (deleteForm (deleteAction forms) [heading] identifier)
  where
    identifier = articleId article
    tags = tagList (articleTags article)
    mayEdit = mayChangeTitle grant identifier || mayChangeTags grant identifier
    mayDelete = mayDeleteArticle grant identifier

stateText :: ArticleState -> Text
stateText = \case
    Unread -> "Unread"
    Read -> "Read"

stateForm :: Text -> Text -> Revised Article -> Html ()
stateForm action heading (Revised article stored) =
    articleForm "state" action (submitButton opposite (renderEdition (articleId article) stored) [heading] [] label)
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

editForm :: Text -> Maybe (EditInput, EditProblem) -> GrantSummary -> Text -> Revised Article -> Html ()
editForm action rejected grant heading (Revised article stored) = articleForm "edit" action $ do
    when stale $
        div_ [id_ "stale-edit", class_ "error"] "This article changed after you opened the page, so your edit was not saved. Submit the form again to replace what is shown above with the values below."
    when (mayChangeTitle grant identifier) $
        field TitleField "edit-title-problem" (problemText InvalidTitle) "Title" (required_ "" : titleField (text TitleField (renderTitle (articleTitle article))))
    when (mayChangeTags grant identifier) $
        field TagsField "edit-tags-problem" "Separate the tags by commas: at most ten, each with at most 50 characters and no control characters." "Tags, separated by commas" (tagsField (text TagsField (renderTags (articleTags article))))
    submitButton "edition" (renderEdition identifier expected) [heading] [class_ "main"] "Save"
  where
    identifier = articleId article
    (stale, expected, invalid) = case rejected of
        Nothing -> (False, stored, [])
        Just (_, StaleInput) -> (True, stored, [])
        Just (input, InvalidFields fields) -> (False, editedRevision input, fields)
    text name current = fromMaybe current (rejected >>= submittedText name . fst)
    field name problem message = textField problem (if name `elem` invalid then Just message else Nothing) (["stale-edit" | stale] <> [heading])

------------------------------------------------------------------------
-- Forms of one article
------------------------------------------------------------------------

unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle bearer identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm (deleteAction (formsOn bearer)) [] identifier

-- | The checkbox has no name, so only the browser asks for this confirmation.
deleteForm :: Text -> [Text] -> ArticleId -> Html ()
deleteForm action context identifier = articleForm "delete" action $ do
    label_ $ do
        input_ ([type_ "checkbox", required_ ""] <> describedBy context)
        " Delete this article permanently"
    submitButton "article" (renderArticleId identifier) context [] "Delete"

-- | A form of this kind that posts to this address, and whose 'submitButton' names the article.
articleForm :: Text -> Text -> Html () -> Html ()
articleForm kind action = form_ [class_ kind, method_ "post", action_ action]

-- | A button that sends a field with this name and value, and refers to the elements with these identifiers.
submitButton :: Text -> Text -> [Text] -> [Attribute] -> Html () -> Html ()
submitButton name value context attributes = button_ (attributes <> [name_ name, value_ value] <> describedBy context)

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

{- | A text field, which is marked as invalid if there is a message about its submitted value.
The message gets the first identifier, and the field refers to it and to the elements with the other identifiers.
-}
textField :: Text -> Maybe (Html ()) -> [Text] -> Html () -> [Attribute] -> Html ()
textField problem message context label attributes = do
    mapM_ (div_ [id_ problem, class_ "error"]) message
    label_ $ do
        label
        " "
        input_ (attributes <> [invalidValue | isJust message] <> describedBy ([problem | isJust message] <> context))

titleField :: Text -> [Attribute]
titleField title = [name_ "title"] <> unknownLanguage <> [maxlength_ "4096", value_ title]

-- | Without @maxlength@, because every article would repeat it for a text that hardly anyone pastes.
tagsField :: Text -> [Attribute]
tagsField tags = [name_ "tags"] <> unknownLanguage <> [value_ tags]
