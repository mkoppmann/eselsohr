## MODIFIED Requirements

### Requirement: Pages of the bound collection
Listing the bound collection SHALL return one page of at most 50 of its unread or of all its articles, newest first and in a fixed order for articles of the same time.
The caller can limit both lists to the articles with a tag, to those that a search finds, or to both.
Beside this page, it returns the articles directly before and after it, the number of pages, and the numbers of unread and of all articles within these limits.
The number of all articles of the collection is returned too, whatever the limits are.
It also returns the most used tags of the whole collection, at most 200, with the number of articles that have each of them.
A page number after the last page SHALL give the last one, and an empty list has one empty page.
The caller can name an article, whose page is then returned instead, from the first of these lists that contains it: the requested one, all articles within the limits, and all articles of the collection.
Instead, it can ask for the article with a URL, which is then returned beside the page, with the page that lists it among all articles of the collection.
Everything that one call returns MUST come from the same state of the collection.

#### Scenario: Every article once
- **WHEN** application code lists all pages of a list while nobody changes the collection
- **THEN** they contain each article of this list exactly once, in the order of the list

#### Scenario: Articles with a tag
- **WHEN** application code lists the unread articles with a tag
- **THEN** it receives those that are unread and have this tag, and both numbers count only articles with this tag, beside the number of all articles of the collection

#### Scenario: Page of an article that has been read
- **WHEN** application code lists the unread articles and names an article that has been read
- **THEN** it receives the page of all articles that contains this one

#### Scenario: Page of an article that lost its tag
- **WHEN** application code lists the articles with a tag and names an article without it
- **THEN** it receives the page of all articles of the collection that contains this one

#### Scenario: Named article is missing
- **WHEN** application code names an article or a URL that the collection does not store
- **THEN** it receives the requested page

### Requirement: Own-grant description
A separate read-only grant interface SHALL describe the bound bearer’s own grant: its permissions, its scope, its expiration, if any, and the permissions that a link below it could have, which are none if the grant can’t issue links.
The result SHALL also contain the time of its transaction, since application code has no clock to tell how much time is left.
Both sets SHALL leave out Delegate, InspectLinks, and RevokeLinks where they have no effect, because the grant or the link below it lacks Delegate or is at depth four.
The description MUST NOT reveal the grant’s petname, its ancestors, or any other grant.
It tells a holder who can issue links whether its grant is at depth three, which the holder could also find out by issuing links below each other, and nobody else anything about the depth.
An unknown, expired, or revoked bearer and a bearer for a missing collection MUST all be denied in the same way.

#### Scenario: Describe a one-article grant
- **WHEN** application code describes a bound bearer whose grant has DeleteArticles on one article
- **THEN** it receives that permission, the article’s scope, the grant’s expiration, and the time of the transaction, and no petname or ancestor

#### Scenario: Describe a grant that can issue one more level
- **WHEN** application code describes a grant at depth three with every permission
- **THEN** it receives all of them for the grant, and all except Delegate, InspectLinks, and RevokeLinks for a link below it

#### Scenario: Describe a grant at the last depth
- **WHEN** application code describes a grant at depth four with every permission
- **THEN** it receives all of them except Delegate, InspectLinks, and RevokeLinks for the grant, and none for a link below it

#### Scenario: Describe a revoked grant
- **WHEN** application code describes a bound bearer whose ancestor has been revoked
- **THEN** it is denied
