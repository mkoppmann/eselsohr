## ADDED Requirements

### Requirement: Pages of the bound collection
Listing the bound collection SHALL return one page of at most 50 of its unread or of all its articles, newest first and in a fixed order for articles of the same time.
Beside this page, it returns the articles directly before and after it, and the number of pages, of unread articles, and of all articles.
A page number after the last page SHALL give the last one, and an empty list has one empty page.
The caller can name an article, whose page is then returned instead, from the list of all articles if the requested one does not contain it.
Instead, it can ask for the article with a URL, which is then returned beside the page, with the page that lists it among all articles.
Everything that one call returns MUST come from the same state of the collection.

#### Scenario: Every article once
- **WHEN** application code lists all pages of a list while nobody changes the collection
- **THEN** they contain each article of this list exactly once, in the order of the list

#### Scenario: Page of an article that has been read
- **WHEN** application code lists the unread articles and names an article that has been read
- **THEN** it receives the page of all articles that contains this one

#### Scenario: Named article is missing
- **WHEN** application code names an article or a URL that the collection does not store
- **THEN** it receives the requested page
