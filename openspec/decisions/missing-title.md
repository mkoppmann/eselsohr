# An article whose page has no title

What happens if a holder leaves the title empty, and Eselsohr finds none?
This will be common, because some sites refuse programs, build their pages with a script, or are down.

- Host: the article is added at once, with the host as its title, such as `example.org`. The form says this before, and whoever may change titles can correct it in the list.
- Question: nothing is added, and the form appears again with the host as the suggested title. The holder can then enter a better one while the page is still in mind, but has to submit twice, and whoever closes the page too early loses the bookmark.

Assumption: the host.
A bookmark manager shouldn’t lose a bookmark because a site doesn’t answer, and a holder who cares about the title can enter it from the start.
A link that only adds can’t correct the title, but it can’t correct any other either.
With the question, such a link could also make Eselsohr visit any number of pages without a title while the collection shows nothing of it.

Changing it later means another result of one function, a message in the add form, and a paragraph in the specs.

Relied on by: the change [add-restricted-metadata-fetch](../changes/archive/2026-12-25-add-restricted-metadata-fetch/design.md#additions-without-a-title), `addWithFetchedTitle` in `Eselsohr.Fetch.Addition`, and the text of the add form.
