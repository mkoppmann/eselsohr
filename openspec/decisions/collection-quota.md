# Size of the collection quota

How many articles may one collection hold?

- 1,000
- 5,000
- 10,000

Assumption: 5,000.
With [add-page-design](../changes/add-page-design/design.md), a page lists only 50 articles, but the Store still reads and checks all of them.
This takes about 100 ms for 5,000 articles on a cloud machine and grows with their number.
Reaching 1,000 articles over the years seems likely for a single owner.

Changing it later costs one constant.
A lower quota removes nothing, and only blocks additions until the collection is below it again.

Relied on by: nothing yet.
