# Tasks

The tasks run in this order, one pull request each, after `add-manual-bookmark-web` is archived.
Every pull request shows its pages as screenshots, as AGENTS.md describes under Pull requests.
No task changes the Store, the runtime, the storage adapter, or the schema.

## 1. Stylesheet and structure

- [x] 1.1 Embed the stylesheet and allow it in the policy.
  - Goal: every page, including the fixed ones, has the design’s colors, font, and width; this comes first, because the later tasks only add rules to the stylesheet.
  - Scope: `Eselsohr.Web.Style` with the stylesheet, its colors as custom properties, and the source expression for `style-src`; the `style` element, the language, and the header in `document`; the policy in `securityHeaders`.
  - Non-goals: new markup for articles and forms.
  - Likely files: `v2/web/Eselsohr/Web/Style.hs`, `v2/web/Eselsohr/Web/Html.hs`, `v2/web/Eselsohr/Web/Server.hs`, `v2/eselsohr-v2.cabal`, `v2/test-web/`.
  - Dependencies: `adopt-bluefin-capabilities` and `add-manual-bookmark-web`.
  - Completion checks: `scripts/check.sh` with tests that compute the contrast of every pair of colors that a rule uses, in both schemes, and that compare the digest in the policy with the content of the `style` element of every fixed page and a bearer page; the freeze file is unchanged; Chromium reports no violation of the policy, and ignores a second `style` element.
  - Security constraints: the policy contains neither `'unsafe-inline'` nor a host, and the stylesheet contains no `url()`, `@import`, or request data.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux: `scripts/check.sh` passed, and the freeze file is unchanged.
    Chromium applied the stylesheet to the owner page, the deletion notice, and the invalid-link page in both color schemes without a violation, and ignored a second `style` element, a `style` attribute, and a stylesheet that differs from the digest.
  - Unverified: Safari and Firefox.
- [x] 1.2 Give articles and forms their structure.
  - Goal: the page has the markup of `design.md`, with folded forms and problems that are announced.
  - Scope: the colors for errors and for the folded corner; a heading, the line of details with the host, and an identifier per article; `details` for the add form and for the title and deletion forms; the checkbox before a deletion; `aria-describedby` for repeated controls; `aria-invalid` and a reference to the message for rejected fields; a page title that starts with the problem.
  - Non-goals: filter, pages, and fragments.
  - Likely files: `v2/web/Eselsohr/Web/Page.hs`, `v2/web/Eselsohr/Web/Style.hs`, `v2/src/Eselsohr/WebUrl.hs` for the host of a URL, `v2/test/Values.hs`, `v2/test-web/PageTests.hs`.
  - Dependencies: 1.1.
  - Completion checks: `scripts/check.sh` with tests over the grant table of the web design: which forms are folded, open, or absent, and what the fold is called, every reference points to an identifier that exists once in the page, every field has a label, every element that shows a stored title declares its language as unknown and has a direction and a block of its own, and a title with markup stays text in each place that shows it; `scripts/screenshots.js`, extended to fail if a page with the longest title and URL needs horizontal scrolling at a width of 320 pixels, if a link or control is smaller than 24 by 24 pixels, also with a title of one character, or if the console is not empty; Chromium asks for the confirmation of a deletion.
  - Security constraints: a page without ReadArticles contains no title, URL, host, or state, also not in an attribute.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed.
    The checks of the script failed as intended when the page lost the wrapping of long words, the block of a title, or the required confirmation, when it got a `style` attribute, and when the button for the read state was clipped.
    Chromium also needed no horizontal scrolling at a width of 320 pixels on the pages of an add-only holder, a reader, a holder who may also change the read state, a holder of one article, and a delete-only holder.
  - Unverified: Safari, Firefox, and screen readers.

## 2. Long lists

- [x] 2.1 Split the list into pages and filter it.
  - Goal: a page lists at most 50 articles, and a collection opens with the unread ones.
  - Scope: `Eselsohr.Web.View` with the filter, the page number, their parser and rendering, and the function that orders and cuts the list; the links and counts on the page; the list and page number in its title; the link to a stored article after a rejected addition; the page that lists the article of a rejected edit, because the submitted title would otherwise be lost; the texts for an empty list.
  - Non-goals: forms and redirects, which still lead to the first page of the unread articles.
  - Likely files: `v2/web/Eselsohr/Web/View.hs`, `v2/web/Eselsohr/Web/Page.hs`, the module that builds the responses, `v2/eselsohr-v2.cabal`, `v2/test-web/`.
  - Dependencies: 1.2.
  - Completion checks: `scripts/check.sh` with properties that the pages of a generated list contain every article once and in order, also with equal creation times, that parsing a rendered view returns it, that every query gives a page, and that a page of 50 articles with titles and URLs of 60 characters stays below 92 KB, which leaves 8 KB of the limit to the form actions of 2.2; HTTP tests of both filters, a page after the last one, a stored URL on another page, a one-article grant, and an add-only grant with `all` in its address.
  - Security constraints: a query changes nothing on the page of a grant without ReadArticles, and links contain only the parsed filter and number.
  - Execution: owns the manifests.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed.
    The script now also follows the link to a stored article on the second page at a width of 320 pixels, and Chromium scrolls to this article.
  - Unverified: Safari, Firefox, and screen readers.
- [x] 2.2 Return to the same place after a submission.
  - Goal: a holder can work through a list without searching for its place again.
  - Scope: the filter and page number in every form action, and the fragments of `design.md`; the redirects that contain them; a rejected submission that shows the submitted list; the message about a rejected read state at the top of the page; the limit of 100 KB in the test of the size.
  - Non-goals: positions other than the page number.
  - Likely files: `v2/web/Eselsohr/Web/View.hs`, `v2/web/Eselsohr/Web/Page.hs`, the module that builds the responses, `v2/test-web/`.
  - Dependencies: 2.1.
  - Completion checks: `scripts/check.sh` with HTTP tests that submit each form from the second page of the unread list, with a crafted query and `goto`, with a rejected title whose article has left the unread list, and with the deletion of the last article of the last page; Chromium marks two articles as read in a row and stays at its place in the list, and shows the message about a rejected read state without scrolling.
  - Security constraints: the location of a redirect is rendered from the parsed view and the presented bearer; a property over generated queries checks that nothing else reaches it.
  - Verified on x86-64 Linux: `scripts/check.sh` and `scripts/screenshots.js` passed.
    The script now also marks three articles in a row as read, the last two with the keyboard, and Chromium continues at the next article each time.
    It also submits an outdated read state from the middle of the list, and Chromium shows the message at the top.
  - Unverified: Safari, Firefox, and screen readers.

## 3. Review

- [x] 3.1 Review the pages in a browser with fresh eyes: the owner, a reader, an add-only holder, a holder of one article, and every fixed page, in both color schemes, with forced colors, with text enlarged to 200%, with the text spacing of WCAG 1.4.12, with a keyboard only, and with axe-core run from outside of the repository; record the results, and Safari and screen readers as unverified if nobody could test them.
  - Reviewed: the pages of an owner with a short, a long, and an empty collection and with extreme articles, of readers with and without further permissions, of an add-only holder, of holders of one article, and of a link without usable permissions, the deletion notice and the invalid-link page, which share their markup with the other fixed pages, and the pages after an addition and after each kind of rejected submission.
  - Found and fixed: in WebKit, the Tab key stopped at every hidden field, because the rule for form fields gave them a box; the box of an unread article had a gap in its border in forced colors; the links between pages needed horizontal scrolling with text at 200%; and the message about a rejected read state said “this article” before it named one.
  - Verified in Chromium: the layout at widths of 320, 640, 844, and 1000 pixels, in both color schemes, in forced colors, with text at 200%, and with the text spacing of WCAG 1.4.12; the order and the visible focus of all controls with the Tab key; and axe-core 4.14.1 with its rules for WCAG 2.2 at level AA and for best practices, without a violation.
    Its rule for level AAA reports the light link color, whose contrast `design.md` accepts.
  - Verified in Firefox 162 and WebKitGTK 2.52.6: the layout, axe-core, the policy, the place after a submission, editing with the keyboard, the confirmation of a deletion, and rejected submissions.
  - Verified with Orca 46.1 in Firefox: headings, folds, the title of the article at each repeated control, the article at which a holder continues after marking one as read, and the title of the page, the message, and the field after a rejected submission.
  - Unverified: Safari on a Mac or a phone, and VoiceOver, TalkBack, and NVDA.
- [x] 3.2 Sync the specs, archive the change, and update the status in `AGENTS.md`.
