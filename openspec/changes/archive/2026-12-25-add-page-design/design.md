# Design

## Context

The bearer page of `add-manual-bookmark-web` renders the add form, a list with a title form for every article, and, with its last tasks, a read-state and a deletion form as well.
It has no styles, because the content security policy allows none, and it always lists the whole collection.
With titles and URLs of about 60 characters, 5,000 articles make 3.2 MB of HTML with only the title forms.

### Legacy evidence

The legacy [stylesheet](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/static/style.css) shows articles as dotted boxes in one narrow column, with a line of small details and actions below each title.
This follows [Miniflux](https://github.com/miniflux/v2), whose lists consist of text, borders, and little else.
Its actions are icons without text, and its pages load the stylesheet from a static directory that has to be deployed with the executable.

## Goals / Non-Goals

**Goals:**

- A page that is pleasant to use on a phone, with a keyboard, and with a screen reader.
- Pages whose size doesn’t depend on the size of the collection.
- No new authority: the page still consists of one response, and nothing in it can run code.

**Non-Goals:**

- Pixel-identical pages in every browser; form controls and the marker of a folded form look as the browser draws them.
- Search, sorting, and settings.

## Decisions

### Look

One column of at most 42 rem holds everything, in the font of the system and at its size.
Each article is a dotted box with its title, a line of details, and its actions.
Unread articles have a bold title and a folded corner at the top right, which is an “Eselsohr”, drawn with a gradient instead of an image.
In forced colors, which hide the gradient, the box keeps its corner instead.
The line of details starts with the word “Unread” or “Read”, followed by the host of the URL, so a reader of a shared collection sees where a title leads.

| Name | Used for | Light | Dark |
| --- | --- | --- | --- |
| Background | the page, form fields, and text on filled buttons | `#fff` | `#1a1a1a` |
| Text | titles of pages, labels, and notices | `#222` | `#e2e2e2` |
| Quiet | details and the expiration | `#595959` | `#a8a8a8` |
| Line | borders of boxes and form fields | `#767676` | `#858585` |
| Link | links, buttons, and the focus | `#2458b3` | `#92b8f5` |
| Error | messages, invalid fields, and deletion | `#a8201a` | `#ff9d94` |
| Fold | the folded corner, which only repeats the word | `#c9d8f2` | `#3c5580` |

Every color of text has a contrast of at least 7:1 to the background except the light link with 6.7:1, and the lines have at least 4.5:1.

### Stylesheet in the page

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Delivery | a `style` element in every page; a stylesheet at a path of its own | In the page. A separate path would be the first resource that needs no bearer and the first response that a browser may cache, and the page would arrive in two steps. The cost is about 3 KB per page. |
| Permission | the digest of the stylesheet in `style-src`; `'unsafe-inline'`; a nonce | The digest. `'unsafe-inline'` would also allow styles in injected markup, and a nonce needs randomness for every response. |
| Digest | computed from the stylesheet at runtime; written into the source | Computed, so the two can’t differ. It needs `cryptohash-sha256` and `base64-bytestring`, which the storage adapter uses already. |

The stylesheet is a constant of a new module `Eselsohr.Web.Style`, which also exports the source expression for the policy.
Its colors are custom properties, and a test reads them and the rules that use them from the stylesheet, so it computes the contrast of what browsers receive.
Pages use no `style` attribute, because the digest doesn’t cover it.

### Markup of an article

```html
<li id="ARTICLE" class="unread">
  <h2><a id="title-1" lang="" dir="auto" href="URL" rel="noreferrer noopener">TITLE</a></h2>
  <p class="quiet">Unread, HOST, added <time>2026-12-23</time></p>
  <form class="state" method="post" action="/b/BEARER/state?all&amp;page=2#ARTICLE">
    …<button aria-describedby="title-1">Mark as read</button>
  </form>
  <details>
    <summary aria-describedby="title-1">Edit</summary>
    <form class="title" method="post" action="/b/BEARER/title?all&amp;page=2#ARTICLE">…</form>
    <form class="delete" method="post" action="/b/BEARER/delete?all&amp;page=2#NEIGHBOR">…</form>
  </details>
</li>
```

Titles are headings, because screen readers can jump from one heading to the next.
Nobody records the language of a title, so every element that shows a stored title has an empty `lang`, which declares its language as unknown instead of English.
Its direction is unknown too, so these elements have `dir="auto"`, as the pages do already.
A title also stays in a block of its own, the heading or a paragraph of a message, because a title with U+2069 and U+202E would otherwise reverse the text after it in spite of `dir`.
The controls inside the fold refer to the title as well, so up to six references repeat its identifier.
It is therefore the position in the list, because the identifier of the article would make a page of 50 articles about 12 KB larger.
Marking an article as read is the action that is used most, so it stays outside the fold.
The fold is called “Edit” if the grant may change the title, “Delete” if it may only delete, and is missing if it may do neither.
The add form is folded as soon as the page belongs to a reader whose collection has articles, so it is open for an add-only holder and in an empty collection.
A fold with a message about a rejected submission is rendered with `open`.
The message stands above its field, which refers to it and is marked as invalid.
The field of a stale title only refers to the message, because the same title is accepted when the holder submits it again.
The message about a stale read state stands at the top of the page, for the reason given under “Returning to the same place”.

Deleting an article can’t be undone, and WCAG accepts a confirmation as protection against mistakes in this case (3.3.4).
A required checkbox beside the button provides it without another page or a script, as in its technique [G155](https://www.w3.org/WAI/WCAG22/Techniques/general/G155).
The browser enforces it, and the server doesn’t check it, because it protects against a wrong tap and not against a client.

### Filter and page in the query

`GET /b/<bearer>` lists the unread articles, and `GET /b/<bearer>?all&page=2` the second page of all articles.
The author decided that a collection opens with its unread articles, as in Miniflux.
This also holds for a link that is shared for reading, although the read state belongs to the article, so its holder doesn’t see at first what someone else has read.
The link to all articles therefore always shows their number.

The query is parsed into a view, which consists of a filter and a page number, and everything else in it is ignored as before, so parameters that chat applications append still do no harm.
As with `added`, the name `all` alone lists all articles, whatever its value is, and the first `page` counts.
A page number that isn’t a positive number counts as the first page, and one after the last page shows the last, since the list gets shorter while its holder works through it.
An empty list has one page, which says “No articles yet.” if the collection is empty and “No unread articles.” otherwise.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Place | query parameters; path segments | The query. It selects what a holder sees of the same page, while a path selects the operation, and unknown segments still receive the invalid-link page. |
| Page size | 50; 100 as in Miniflux; a setting | 50, which makes about 95 KB of HTML with all forms if titles and URLs have 60 characters. A setting would need a place to store it. |
| Pages | numbers; a position such as “older than this article” | Numbers. An article that moves to the next page while someone adds another is acceptable, and “Page 2 of 3” tells more than a position. |
| Where the list is cut | in the page function; in SQL | In SQL, through the listing of `add-paged-reads`. The page function did it at first, which kept the order, the filter, and both counts in one place, but the work for every page grew with the whole collection. |

Articles with the same creation time are ordered by their identifier, because one could otherwise appear on two pages or on none.
The page shows the number of all and of unread articles, which a reader of the whole collection could count anyway.
The title of the page names the list and, if it has several pages, the number of this one, because a screen reader announces it first after a link has been followed.
Only the page of a whole-collection reader has a filter, pages, and counts.
On every other page, the view has no effect, and links and forms contain no query.

A reader who adds a stored URL may not see the article on the page it returns to, so the message names this article and links to its entry in the list of all articles, which contains it whether it has been read or not.
This title stands in a paragraph of its own below the text, inside the element that the URL field refers to.
The Store returns it beside the page, since it can be on any other one.

The pure module `Eselsohr.Web.View` parses and renders a view, and `Eselsohr.Listing` defines it together with the arithmetic of the pages.

### Returning to the same place

Without a script, every submission loads the page again, and a reader who marks the thirtieth article as read would start at the top.
The action of a form therefore carries the view that the page was rendered with, and the redirect contains it again.
The server parses it like that of a GET request and renders the location from the parsed view, so nothing else from the request reaches it.
It does so for every grant, since a view that someone adds to the form of another holder has no effect there either.

The fragment of the action selects the article at which the holder continues.
A browser keeps the fragment of a form’s action when the redirect has none (RFC 9110, section 10.2.2), scrolls to the article, and continues there with the Tab key.
Chromium and WebKit continue at the title of the article, and Firefox at the button after it.
The server never receives it and needs no code for it.
The next article of the list may be on the next page when the form is rendered, but it moves up to this one when the article of the form disappears.

| Submission | Article in the fragment |
| --- | --- |
| Title, and read state in the list of all articles | the same article |
| Read state in the unread list, and deletion | the next article of the list, or the previous one if this is the last, because this one disappears; none if it is the only one |
| Addition | none, because the new article is at the top of the first page |

A rejected edit answers with the page that lists its article, whatever the submitted filter and page number are, because the form with the submitted title would otherwise be missing.
If the submitted list no longer contains the article because it has been read in the meantime, this is the list of all articles.
If the article no longer exists, the page shows the submitted view, and a rejected addition shows the first page of the submitted filter.

The fragment of a rejected title names the article with the message, but that of a read state can name the next article, whose place is often far from the message.
The title of the page isn’t enough to notice this, because most browsers on phones don’t show it.
The message about a read state therefore stands at the top of the page, with a link to its article, and the articles below it have no identifiers.
Browsers stay at the top when a fragment has no target.
Orca announces the title of the page and starts there too, so it reaches this message right after the heading.
The attribute `autofocus` can’t lead to a message at the article instead, because it has no effect when the fragment has a target.

### Accessibility

WCAG 2.2 at level AA is the yardstick, but not a claim, because the checks cover only a part of it:

| Property | Checked by |
| --- | --- |
| Language, titles, headings, labels, references between controls, titles, and messages | tests of the rendered HTML |
| Contrast of the colors | a test over the rules of the stylesheet |
| Width of 320 pixels, also with text enlarged to 200%, size of controls, content security policy, and an empty console | Chromium, for every pull request that changes a page |
| Focus order, forced colors, wider text spacing, axe-core, WebKitGTK, Firefox, and Orca with Firefox | by hand, in the review at the end of this change |
| Safari on a Mac or a phone, and VoiceOver, TalkBack, and NVDA | nothing yet |

Buttons, form fields, folds, and the links between pages and lists are at least 44 pixels high, which is more than the 24 that WCAG asks for at this level (2.5.8).
The link of a title fills the width of its box, so a short title is not a small target, and the checkbox measures 24 pixels.
The button for the read state has no border, so it is underlined, because its color alone wouldn’t show that it is a control (1.4.1).
The links between pages and those to the two lists wrap if they don’t fit beside each other, which happens on a phone with enlarged text.
Form fields use a font of at least 16 pixels, because Safari on a phone otherwise zooms in when one gets the focus.
Nothing on the page moves, so there is nothing to reduce for people who are sensitive to motion.

### Sustainability

The [Web Sustainability Guidelines](https://www.w3.org/TR/2026/NOTE-web-sustainability-guidelines-20261214/), a W3C Group Note, are an orientation and not a claim either.
They refer to WCAG for accessibility, and most of what they say about pages describes this design: system fonts, no images, scripts, or animations, native controls, folded forms, pages instead of an endless list, and the color scheme that the reader prefers.
They also ask for limits (3.1), so a test keeps a page of 50 typical articles below 100 KB.

The design deviates from them in these points:

| Guideline | Deviation and reason |
| --- | --- |
| 4.3 Compression | Pages aren’t compressed; see below. |
| 4.2 Caching | The stylesheet is sent with every page instead of being cached; see “Stylesheet in the page”. The pages themselves must not stay readable after a grant has ended, which the guideline asks for as well. |
| 3.2 Minified code | The stylesheet keeps its line breaks and spaces. Removing them saves about 400 bytes per page and needs a build step or makes the source hard to read. |
| 2.13 Printed documents | There is no print stylesheet, because a list of links is of little use on paper. |

### No compression

The size of a page matters, because the reverse proxy should not compress it.
A page contains its bearer beside titles that others may have added, and the length of a compressed page could reveal parts of the bearer to someone who adds titles and observes the traffic, as in BREACH.
Leaving the bearer out of the page wouldn’t help, because the titles of other articles are just as confidential to a holder who may only add some.
The sustainability guidelines ask for compression, but not at the expense of security.
`add-native-deployment` documents this for the proxy.

## Risks / Trade-offs

- [Safari differs from WebKitGTK, which shares its engine and accepts the digest] → The page stays usable without the stylesheet, and nobody has tried it on a real phone yet.
- [VoiceOver on iOS has had [errors](https://bugs.webkit.org/show_bug.cgi?id=108979) that hide whether a `details` element is open] → The forms inside are reached in the normal reading order after opening; `details` is still preferred to a script.
- [Searching with the browser covers only one page of the list] → Accepted; a search over titles would be a change of its own.
- [A copied address contains the filter, the page number, and the identifier of an article] → None of them grants anything or shows more than the bearer in the same address does.
- [The list changes between two pages] → An article can be skipped or repeated once; nothing is lost.
