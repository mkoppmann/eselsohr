# The permission for tags

Who may see and change the tags of an article?

- With the title: a link that allows changing titles also allows changing tags, and whoever may read an article sees its tags.
- Separate: a permission of its own for changing tags, with another checkbox in the form for links. Everyone who may read an article still sees them.
- Private: only links to the whole collection show and change tags, so someone who receives a single article doesn’t learn how its owner files it.

Assumption: with the title.
Both describe an article in a few words and are edited in one form, and a seventh checkbox for a rare wish makes every link harder to choose.
The read state, which also tells something about the owner, is already visible to everyone who may read the article.
The cost is that a tag like `gift ideas` can tell the recipient of a link more than its owner intended, and this can’t be taken back, so the form for links says that tags are visible.

Changing it to “private” later costs a condition in the policy and in the pages.
A separate permission changes the schema and the stored grant of every owner, so it is cheap only until the first backup command is released, which fixes the schema.

Relied on by: tasks 1.1, 2.1, and 2.2 of the change [add-tags-and-search](../changes/add-tags-and-search/design.md#tags).
