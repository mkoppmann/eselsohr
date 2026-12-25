# Proposal

## Why

The bearer page works, but it is an unstyled list in which every article carries all of its forms.
A long collection is therefore hard to read, above all on a phone, and the page grows with every article.
It also makes assistive technology guess: the page declares no language, and the same buttons repeat for every article without naming it.

This change gives the pages a minimal design that works on phones, with a keyboard, and with a screen reader, and splits a long list.
It has no number of its own among the milestones and comes between M6 and M7, because sharing adds more forms to the same page.

## What Changes

- Add one small stylesheet with light and dark colors, embedded in each page and allowed by its digest in the content security policy.
- Show each article as a box with its title, read state, host, and date, and fold the add, title, and deletion forms.
- Ask for a confirmation before a deletion.
- Split the list into pages of 50 articles and open a collection with its unread articles; the query of the bearer URL selects all articles and the page.
- Return to the same place in the list after an edit or a deletion.
- Announce rejected submissions in the title of the page and at the field they concern.

## Capabilities

### New Capabilities

- `page-design`: the stylesheet, colors, small screens, keyboard use, and structure for assistive technology.

### Modified Capabilities

- `article-management`: pages, the lists of unread and of all articles, folded forms, and the place to which a submission returns.
- `web-interface`: the interpreted query parameters, the redirects that keep them, and a policy that allows the stylesheet.

## Non-goals

- JavaScript, images, web fonts, themes, or settings for the design.
- Searching articles, which would need its own decision about search terms in URLs.
- New operations, or changes to the Store, the schema, or the operation policy.
- The forms for sharing and link management, which `add-link-sharing-and-owner-lifecycle` adds in the same style.
- A claim of conformance with WCAG or the Web Sustainability Guidelines.

## Dependencies and approval gates

Depends on `adopt-bluefin-capabilities` and on `add-manual-bookmark-web`, which has to be archived first, because this change modifies requirements that it adds.
The author approved the direction: a minimal design inspired by Miniflux, without JavaScript, with dark mode, an unread filter, pages, and folded forms.
The author also decided that a collection opens with its unread articles.

## Impact

- The modules of the web component that render pages and build responses, two new pure modules for the stylesheet and the view of the list, and a function in `Eselsohr.WebUrl` that returns the host.
- `cryptohash-sha256` and `base64-bytestring` become direct dependencies of the web component; both are pinned and used by the storage adapter already.
- The tests of the web component; the storage adapter and the runtime stay unchanged.
