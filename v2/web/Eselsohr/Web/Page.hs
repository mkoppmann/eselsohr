{- |
Module      : Eselsohr.Web.Page
Description : The page of a presented bearer

'renderBearerPage' renders the one page of a bearer from the description of its grant and what this grant lets its holder read, as t'Readable'.
It is a pure function: the page shows only what the grant permits, and every link and form target is built from the presented bearer text.
Its heading names the grant's scope, a collection or an article.

A grant with ReadArticles sees its articles, each with its title as a heading that links to its URL, its read state, the host of the URL, and the day it was added; titles and URLs are escaped text.
Nobody records the language or the direction of a title, so every element that shows one declares both as unknown.
A title also has a block of its own, because the effect of characters that reverse the direction ends only with a block; one title could otherwise reverse the text after it.

If this grant covers the whole collection, the page shows the t'Listing' that was read for it, which is one page of the unread or of all articles, with links to both lists and to the neighboring pages.
The links and the actions of the forms contain nothing except the t'View' of this listing and the bearer.
The page of any other grant has no lists, counts, or page numbers.

The action of each form on this page contains the view as its query, so that the response shows the same list and page number again.
Its fragment names the article at which the holder continues, because browsers keep it when a redirect has none.
This is the article of the form or, if the submission removes it from the list, its neighbor as 'withNeighbors' defines it.
After a rejected read state, the list contains no target for this fragment, because the browser would skip the message at the top of the page.
The add form has no fragment, since a new article is the first of the list.

A grant with AddArticles on the whole collection, as 'mayAddArticles' decides, sees the add form, which posts to @/b/\<bearer\>/add@.
A grant that may change the read state of a listed article, as 'mayChangeReadState' decides, sees a button for the opposite state, which posts the identifier, the stored revision, and this state to @/b/\<bearer\>/state@.
A grant that may change the title of a listed article, as 'mayChangeTitle' decides, sees a title form, which posts the article’s identifier, its stored revision, and the new title to @/b/\<bearer\>/title@.
A grant that may delete a listed article, as 'mayDeleteArticle' decides, sees a deletion form, which posts the identifier to @/b/\<bearer\>/delete@.
Its checkbox makes the browser ask for a confirmation, which the server never receives.
Without ReadArticles, a grant limited to one article sees this form on a page without the title or URL, while one for the whole collection can’t name an article and sees no form.
A grant that permits none of this sees a page without articles or forms.
A grant that may issue a link that allows something, as 'mayShare' decides, sees a button that opens the page with the forms for links to its scope.
In the list of a collection, another button at each article opens this page for the article.
All of these buttons belong to one form, whose request changes nothing and which contains the view for the way back, because a link at each article would repeat the bearer.
If such a grant may see the links below it, as 'mayInspectLinks' decides, it also sees a link to the page that lists them.
Without the button there is no such link either, because the grant can create no links, or only for articles that its page doesn’t show.
Below the list, the owner, whom 'mayDeleteCollection' recognizes, sees a link to the page that deletes the collection.

The title and deletion forms of a listed article are folded, and so is the add form if the holder may read the articles of the collection and there are some.
Every control in the list refers to the title of its article, because its own text is the same for each of them.

t'PageExtras' adds what a submission led to: the fixed notice that an article was submitted, after the redirect of an addition, or the submitted values with a message for each problem, after a submission that was not applied.
The title of the page then starts by saying that nothing was saved, and a field refers to the message about it.
The message about a full collection stands above the fields of the add form, because it is about neither of them.
The submitted values appear only as escaped text in the form they came from, which is unfolded.
The message about a stored URL contains the title of the article that the listing found, with a link to the place of this article in the list of all articles.
A rejected title is shown at the form of its article, and a rejected read state in a message with a link to the article.
If the page doesn’t contain the article, a notice says that it no longer exists, because a listing for a rejected edit is the page of its article.
After a stale title edit the form carries the stored revision, so submitting it again replaces the title that the page now shows, and the field doesn’t count as invalid.
After an invalid title it keeps the submitted revision, so an article that changed in the meantime still conflicts.
The reason why a request for a link created none stands at the top of the page.

An expiring grant also shows its deadline and the time left, as 'expiration' writes them.
-}
module Eselsohr.Web.Page
    ( Readable (..)
    , PageExtras (..)
    , plainPage
    , renderBearerPage
    , mayAddArticles
    , mayChangeTitle
    , mayChangeReadState
    , mayDeleteArticle
    , mayIssueLinks
    , mayInspectLinks
    , mayRevokeLinks
    , mayShare
    , mayDeleteCollection
    , ownScope
    , shareable
    , listAddress
    , returnAddress
    , describedBy
    , invalidValue
    ) where

import Control.Monad (unless, when, zipWithM_)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (defaultTimeLocale, formatTime)
import Eselsohr.Article (Article (..), ArticleState (..), renderTitle)
import Eselsohr.Capability (Permission (..), Permissions, Scope (..))
import Eselsohr.Id (ArticleId, renderArticleId)
import Eselsohr.Link (LinkScope (..))
import Eselsohr.Listing (Filter (..), Listing (..), Sizes (..), View (..), listingPages, withNeighbors)
import Eselsohr.Store (DescribedGrant (..), GrantView (..), Revised (..), Revision (..))
import Eselsohr.Web.Form (AddInput (..), AddProblem (..), LinkProblem (..), RejectedEdit (..), TitleInput (..), TitleProblem (..), emptyAddInput, rejectedArticle)
import Eselsohr.Web.Html (document)
import Eselsohr.Web.View (renderView, viewFields)
import Eselsohr.Web.Wording (Subject (..), effective, expiration, subjectOf)
import Eselsohr.WebUrl (renderWebUrl, urlHost)
import Lucid
import Lucid.Base (makeAttribute)

-- | What a grant lets its holder read of its scope.
data Readable
    = -- | The grant has no ReadArticles.
      NothingReadable
    | ReadableCollection (Listing (Revised Article))
    | ReadableArticle (Maybe (Revised Article))

-- | Whether the page shows a submission notice, and the input of a submission that was not applied.
data PageExtras = PageExtras
    { extrasSubmitted :: Bool
    , extrasInput :: AddInput
    , extrasRejected :: Maybe RejectedEdit
    , extrasLink :: Maybe LinkProblem
    }

-- | A page without a notice or submitted values.
plainPage :: PageExtras
plainPage = PageExtras False emptyAddInput Nothing Nothing

renderBearerPage :: Text -> PageExtras -> DescribedGrant -> Readable -> LazyByteString
renderBearerPage presented extras (DescribedGrant instant view) readable = renderBS . document title heading $ do
    when (extrasSubmitted extras) $ p_ [class_ "notice"] "Your article was submitted."
    when missing $ p_ [class_ "error"] "The article you edited no longer exists."
    mapM_ (p_ [class_ "error"] . linkProblemText) (extrasLink extras)
    mapM_ (staleState presented (listingView <$> listing)) stale
    mapM_ (\deadline -> p_ [class_ "quiet"] ("This link " <> toHtml (expiration instant deadline) <> ".")) (viewExpiresAt view)
    when mayAdd (addForm presented (extrasInput extras) listing)
    when (mayShare view (ownScope view)) . div_ [class_ "actions"] $ do
        shareButton presented view (listingView <$> listing)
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
    mayAdd = mayAddArticles view
    listing = case readable of
        ReadableCollection shown -> Just shown
        _ -> Nothing
    articles = case readable of
        NothingReadable -> []
        ReadableCollection shown -> listingArticles shown
        ReadableArticle article -> toList article
    stale = [article | Just (StaleState identifier) <- [extrasRejected extras], Revised article _ <- articles, articleId article == identifier]
    missing = any (\rejected -> not (any (concerns rejected) articles)) (extrasRejected extras)
    unsaved = isJust (extrasRejected extras) || isJust (extrasLink extras) || not (null (inputProblems (extrasInput extras)))
    heading = if wholeCollection (viewScope view) then "Collection" else "Article"
    title = (if unsaved then "Not saved: " else "") <> maybe heading listTitle listing

-- | Whether the grant may add articles, which needs AddArticles on the whole collection.
mayAddArticles :: GrantView -> Bool
mayAddArticles view = AddArticles `Set.member` viewPermissions view && wholeCollection (viewScope view)

-- | Whether the grant may change the title of the article, which needs ReadArticles and ChangeTitles on it.
mayChangeTitle :: GrantView -> ArticleId -> Bool
mayChangeTitle = mayEdit ChangeTitles

-- | Whether the grant may change the read state of the article, which needs ReadArticles and ChangeReadState on it.
mayChangeReadState :: GrantView -> ArticleId -> Bool
mayChangeReadState = mayEdit ChangeReadState

-- | Whether the grant may delete the article, which needs DeleteArticles on it, but not ReadArticles.
mayDeleteArticle :: GrantView -> ArticleId -> Bool
mayDeleteArticle = permitsOn [DeleteArticles]

{- | Whether the grant may issue links, which needs Delegate; a description leaves it out for a grant at the last depth.
It also needs a permission that allows something besides, because no link below it could do anything otherwise, and useless links would only use up the places of others.
-}
mayIssueLinks :: GrantView -> Bool
mayIssueLinks view = Delegate `Set.member` effective (subjectOf (ownScope view)) (viewPermissions view)

-- | Whether the grant may see the links below it, which needs InspectLinks; a description leaves it out for a grant that can have none.
mayInspectLinks :: GrantView -> Bool
mayInspectLinks view = InspectLinks `Set.member` viewPermissions view

-- | Whether the grant may revoke links below it, which needs RevokeLinks; a description leaves it out for a grant that can have none.
mayRevokeLinks :: GrantView -> Bool
mayRevokeLinks view = RevokeLinks `Set.member` viewPermissions view

{- | The permissions that a link of this scope below the grant can have and that its holder could use on a page.
A link to the collection without ReadArticles shows no article that could be deleted.
-}
shareable :: GrantView -> LinkScope -> Permissions
shareable view scope = effective subject (if deletable then issuable else Set.delete DeleteArticles issuable)
  where
    issuable = viewIssuable view
    subject = subjectOf scope
    deletable = subject == TheArticle || ReadArticles `Set.member` issuable

-- | Whether the grant can issue a link of this scope that allows something.
mayShare :: GrantView -> LinkScope -> Bool
mayShare view = not . Set.null . shareable view

-- | Whether the grant may delete the whole collection, which only the owner’s may; every other grant expires.
mayDeleteCollection :: GrantView -> Bool
mayDeleteCollection = isNothing . viewExpiresAt

-- | The scope of a link that reaches as much as the grant.
ownScope :: GrantView -> LinkScope
ownScope view = case viewScope view of
    WholeCollection _ -> LinkToCollection
    OneArticle _ identifier -> LinkToArticle identifier

mayEdit :: Permission -> GrantView -> ArticleId -> Bool
mayEdit permission = permitsOn [ReadArticles, permission]

-- | Whether the grant has all the permissions on the article.
permitsOn :: [Permission] -> GrantView -> ArticleId -> Bool
permitsOn permissions view article = all (`Set.member` viewPermissions view) permissions && covered
  where
    covered = case viewScope view of
        WholeCollection _ -> True
        OneArticle _ identifier -> identifier == article

wholeCollection :: Scope -> Bool
wholeCollection = \case
    WholeCollection _ -> True
    OneArticle _ _ -> False

linkProblemText :: LinkProblem -> Html ()
linkProblemText = \case
    LinkArticleGone -> "The article for the new link no longer exists, so no link was created."
    NoPlaceForLink -> "This collection has no place for another link, so none was created. It accepts links again once enough others have been revoked. Expired links count too."

------------------------------------------------------------------------
-- Sharing
------------------------------------------------------------------------

-- | The form that opens the page with the forms for links, whose identifier the buttons at the articles of a list name.
shareButton :: Text -> GrantView -> Maybe View -> Html ()
shareButton presented view listed = form_ [id_ "share", method_ "get", action_ ("/b/" <> presented <> "/link")] $ do
    mapM_ (mapM_ hidden . viewFields) listed
    button_ (if wholeCollection (viewScope view) then "Share this collection" else "Share this article")
  where
    hidden (name, value) = input_ [type_ "hidden", name_ name, value_ value]

------------------------------------------------------------------------
-- Adding articles
------------------------------------------------------------------------

-- | The add form beside a listing with the input of a rejected addition, folded unless it has a message or the holder sees no articles in the collection.
addForm :: Text -> AddInput -> Maybe (Listing (Revised Article)) -> Html ()
addForm presented input listing
    | maybe 0 (sizeAll . listingSizes) listing == 0 = section_ $ do
        h2_ "Add an article"
        form
    | otherwise = details_ [open_ "" | not (null (inputProblems input))] $ do
        summary_ "Add an article"
        form
  where
    form = form_ [method_ "post", action_ ("/b/" <> presented <> "/add" <> foldMap (renderView . listingView) listing)] $ do
        when (FullCollection `elem` inputProblems input) $ p_ [class_ "error"] (problemText FullCollection)
        field "url-problem" "URL" [InvalidUrl, StoredUrl] [type_ "url", name_ "url", maxlength_ "8192", value_ (inputUrl input)]
        field "title-problem" "Title" [InvalidTitle] (titleField (inputTitle input))
        button_ [class_ "main"] "Add"
    field identifier label problems attributes =
        let problem = find (`elem` problems) (inputProblems input)
         in textField identifier (message <$> problem) [] label (attributes <> [invalidValue | isJust problem])
    message problem = do
        problemText problem
        when (problem == StoredUrl) (mapM_ (\(place, Revised article _) -> articleLink presented place article) (listing >>= listingFound))

problemText :: AddProblem -> Html ()
problemText = \case
    InvalidUrl -> "The URL must be a complete http or https address, such as https://example.org/article, without a user name or a port other than the default."
    InvalidTitle -> "The title must contain text, at most 500 characters once spaces are joined, and no control characters."
    StoredUrl -> "This collection already contains an article with this URL, so nothing was added. The article keeps its title."
    FullCollection -> "This collection is full, so nothing was added. It accepts articles again once enough others have been deleted."

------------------------------------------------------------------------
-- Listed articles
------------------------------------------------------------------------

-- | The links to both lists of a collection, one page of the selected list, and the links to its other pages.
collectionList :: Text -> Maybe RejectedEdit -> GrantView -> Listing (Revised Article) -> Html ()
collectionList presented rejected view listing = do
    nav_ [ariaLabel "Lists"] $ do
        listLink OnlyUnread "Unread" (sizeUnread sizes)
        listLink Everything "All" (sizeAll sizes)
    if null (listingArticles listing) && sizeAll sizes > 0
        then p_ "No unread articles."
        else articleList presented rejected view [(places listed neighbor, listed) | (listed, neighbor) <- withNeighbors listing]
    when (listingPages listing > 1) . nav_ [class_ "pages", ariaLabel "Pages"] $ do
        when (page > 1) (pageLink "prev" "Newer" (page - 1))
        span_ (toHtml (pageOf listing))
        when (page < listingPages listing) (pageLink "next" "Older" (page + 1))
  where
    shown@(View chosen page) = listingView listing
    sizes = listingSizes listing
    isTarget = case rejected of
        Just (StaleState _) -> False
        _ -> True
    -- Another read state removes an article from the unread list, and a deletion removes it from both.
    places article neighbor = Places{isTarget, afterTitle = same, afterState = if chosen == OnlyUnread then next else same, afterDeletion = next}
      where
        same = placeOf article
        next = maybe (renderView shown) placeOf neighbor
    placeOf = articlePlace shown . articleId . revisedValue
    listLink list name size =
        a_ (href_ (listAddress presented (View list 1)) : [makeAttribute "aria-current" "true" | list == chosen]) (name <> " (" <> toHtml (Text.show size) <> ")")
    pageLink relation name number = a_ [href_ (listAddress presented (View chosen number)), rel_ relation] name

-- | The name of the selected list, and the page if it has more than one.
listTitle :: Listing article -> Text
listTitle listing = name <> (if listingPages listing > 1 then ", " <> Text.toLower (pageOf listing) else "")
  where
    name = case viewFilter (listingView listing) of
        OnlyUnread -> "Unread articles"
        Everything -> "All articles"

pageOf :: Listing article -> Text
pageOf listing = "Page " <> Text.show (viewPage (listingView listing)) <> " of " <> Text.show (listingPages listing)

-- | The path and query of a view on the page of a bearer.
listAddress :: Text -> View -> Text
listAddress presented view = "/b/" <> presented <> renderView view

-- | The page of the bearer for the way back to a view and, if it is a list, to the place of this article.
returnAddress :: Text -> View -> GrantView -> Maybe ArticleId -> Text
returnAddress presented listed view = \case
    Just identifier | ReadArticles `Set.member` viewPermissions view && wholeCollection (viewScope view) -> "/b/" <> presented <> articlePlace listed identifier
    _ -> listAddress presented listed

-- | The query of a view and the fragment of an article that it lists.
articlePlace :: View -> ArticleId -> Text
articlePlace view identifier = renderView view <> "#" <> renderArticleId identifier

-- | The title of an article in a message, as a link to its place in a list.
articleLink :: Text -> View -> Article -> Html ()
articleLink presented view article = p_ $ a_ [lang_ "", dir_ "auto", href_ ("/b/" <> presented <> articlePlace view (articleId article))] (toHtml (renderTitle (articleTitle article)))

-- | The message about a read state that was not saved, with a link to the article unless the page has no list.
staleState :: Text -> Maybe View -> Article -> Html ()
staleState presented shown article = div_ [class_ "error"] $ do
    "The article below changed after you opened the page, so your last change was not saved. It is now marked as " <> toHtml (Text.toLower (stateText (articleState article))) <> "."
    mapM_ (\view -> articleLink presented view article) shown

{- | Whether the element of an article is the target of its fragment, and what follows the path in the action of each of its forms.
This is the query of the list and the fragment of the article at which the holder continues.
-}
data Places = Places
    { isTarget :: Bool
    , afterTitle :: Text
    , afterState :: Text
    , afterDeletion :: Text
    }

-- | The places on a page without a list.
noPlaces :: Places
noPlaces = Places False "" "" ""

articleList :: Text -> Maybe RejectedEdit -> GrantView -> [(Places, Revised Article)] -> Html ()
articleList presented rejected view = \case
    [] -> p_ "No articles yet."
    articles -> ul_ (zipWithM_ item [1 :: Int ..] articles)
  where
    item number (places, listed) = articleItem presented places (rejectedTitle listed) view ("t" <> Text.show number) listed
    rejectedTitle listed = case rejected of
        Just (RejectedTitle input problem) | titleArticle input == articleId (revisedValue listed) -> Just (input, problem)
        _ -> Nothing

concerns :: RejectedEdit -> Revised Article -> Bool
concerns rejected listed = rejectedArticle rejected == articleId (revisedValue listed)

{- | A listed article with the forms that the grant permits, and its rejected title if there is one.
Its own title gets the given identifier, which is short because many controls refer to it.
-}
articleItem :: Text -> Places -> Maybe (TitleInput, TitleProblem) -> GrantView -> Text -> Revised Article -> Html ()
articleItem presented places rejected view heading listed@(Revised article _) = li_ ([id_ (renderArticleId identifier) | isTarget places] <> [class_ "unread" | articleState article == Unread]) $ do
    h2_ $ a_ [id_ heading, lang_ "", dir_ "auto", href_ (renderWebUrl (articleUrl article)), rel_ "noreferrer noopener"] (toHtml (renderTitle (articleTitle article)))
    p_ [class_ "quiet"] $ do
        toHtml (stateText (articleState article) <> ", " <> urlHost (articleUrl article) <> ", added ")
        time_ (toHtml (formatTime defaultTimeLocale "%Y-%m-%d" (articleCreatedAt article)))

    when (mayChangeReadState view identifier) (stateForm presented (afterState places) heading listed)
    when (wholeCollection (viewScope view) && mayShare view (LinkToArticle identifier)) $
        button_ ([form_ "share", name_ "article", value_ (renderArticleId identifier)] <> describedBy [heading]) "Share"
    when (mayTitle || mayDelete) . details_ [open_ "" | isJust rejected] $ do
        summary_ (describedBy [heading]) (if mayTitle then "Edit" else "Delete")
        when mayTitle (titleForm presented (afterTitle places) rejected heading listed)
        when mayDelete (deleteForm presented (afterDeletion places) [heading] identifier)
  where
    identifier = articleId article
    mayTitle = mayChangeTitle view identifier
    mayDelete = mayDeleteArticle view identifier

stateText :: ArticleState -> Text
stateText = \case
    Unread -> "Unread"
    Read -> "Read"

-- | The form that offers the opposite read state of a listed article.
stateForm :: Text -> Text -> Text -> Revised Article -> Html ()
stateForm presented place heading (Revised article stored) =
    editForm presented "state" place article stored $
        button_ ([name_ "state", value_ opposite] <> describedBy [heading]) label
  where
    (opposite, label) = case articleState article of
        Unread -> ("read", "Mark as read")
        Read -> ("unread", "Mark as unread")

-- | The title form of a listed article, showing its rejected title again if there is one.
titleForm :: Text -> Text -> Maybe (TitleInput, TitleProblem) -> Text -> Revised Article -> Html ()
titleForm presented place rejected heading (Revised article stored) = editForm presented "title" place article expected $ do
    textField "edit-problem" (titleProblemText <$> problem) [heading] "Title" $
        titleField title <> [invalidValue | problem == Just TitleInvalid]
    button_ (class_ "main" : describedBy [heading]) "Change title"
  where
    (problem, title, expected) = case rejected of
        Just (input, TitleInvalid) -> (Just TitleInvalid, titleText input, titleRevision input)
        Just (input, TitleStale) -> (Just TitleStale, titleText input, stored)
        Nothing -> (Nothing, renderTitle (articleTitle article), stored)

titleProblemText :: TitleProblem -> Html ()
titleProblemText = \case
    TitleInvalid -> problemText InvalidTitle
    TitleStale -> "This article changed after you opened the page, so its title was not replaced. Submit the form again to replace the title shown above."

------------------------------------------------------------------------
-- Forms of one article
------------------------------------------------------------------------

-- | The section for an article that the holder may delete but not read, without its title or URL.
unseenArticle :: Text -> ArticleId -> Html ()
unseenArticle presented identifier = section_ $ do
    p_ "This link lets you delete one article, but not see it."
    deleteForm presented (afterDeletion noPlaces) [] identifier

-- | The deletion form, whose controls refer to the elements with the given identifiers; its checkbox has no name, so the browser only checks it.
deleteForm :: Text -> Text -> [Text] -> ArticleId -> Html ()
deleteForm presented place context identifier = articleForm presented "delete" place identifier $ do
    label_ $ do
        input_ ([type_ "checkbox", required_ ""] <> describedBy context)
        " Delete this article permanently"
    button_ (describedBy context) "Delete"

-- | A form that posts an edit of an article at the expected revision to an action of the bearer.
editForm :: Text -> Text -> Text -> Article -> Revision -> Html () -> Html ()
editForm presented verb place article (Revision expected) fields =
    articleForm presented verb place (articleId article) $ do
        input_ [type_ "hidden", name_ "revision", value_ (Text.show expected)]
        fields

-- | A form that posts the identifier of an article to an action of the bearer, whose path is followed by the place.
articleForm :: Text -> Text -> Text -> ArticleId -> Html () -> Html ()
articleForm presented verb place identifier fields =
    form_ [class_ verb, method_ "post", action_ ("/b/" <> presented <> "/" <> verb <> place)] $ do
        input_ [type_ "hidden", name_ "article", value_ (renderArticleId identifier)]
        fields

------------------------------------------------------------------------
-- Fields
------------------------------------------------------------------------

{- | A required text field after the message about its submitted value, if there is one.
The field refers to this message, which gets the first identifier, and to the elements with the other identifiers.
-}
textField :: Text -> Maybe (Html ()) -> [Text] -> Html () -> [Attribute] -> Html ()
textField problem message context label attributes = do
    mapM_ (div_ [id_ problem, class_ "error"]) message
    label_ $ do
        label
        " "
        input_ (required_ "" : attributes <> describedBy ([problem | isJust message] <> context))

-- | The attributes of a field for a title.
titleField :: Text -> [Attribute]
titleField title = [type_ "text", name_ "title", lang_ "", dir_ "auto", maxlength_ "4096", value_ title]

describedBy :: [Text] -> [Attribute]
describedBy identifiers = [makeAttribute "aria-describedby" (Text.unwords identifiers) | not (null identifiers)]

ariaLabel :: Text -> Attribute
ariaLabel = makeAttribute "aria-label"

-- | Marks a field whose value would be rejected again.
invalidValue :: Attribute
invalidValue = makeAttribute "aria-invalid" "true"
