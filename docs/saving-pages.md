# Saving pages from a phone or browser

The share menu of an iPhone or a word in the address bar of a browser can open the form “Add an article” with the address of a web page.
You then only have to press “Add”, or also enter a title if the server [fetches none](operating.md#titles-of-articles).

## Creating a link

Create a separate link for this, because the device stores it and may synchronize it with your other devices:

1. Open the owner link, or another one that can create further links, and choose “Share this collection”.
2. In the list “Whoever has the link can”, check “add articles” and uncheck reading.
3. Enter for how many days you want to use the link, and a name such as “Phone menu”.
4. Press “Create link”, not “Create link for a device”, whose link can also read, change, and delete all articles.
5. Copy the new link. A one-time link doesn’t work here, because its address changes when somebody opens it.

Whoever finds this link can [only add articles](security-model.md#links-that-only-add), and you can revoke it under “Created links”.
Don’t save pages of Eselsohr itself, because their address is a link too, and everyone who can read the collection would see it.

In the following steps, `LINK` stands for the new link.

## iPhone and iPad

The app Shortcuts adds an entry to the share menu:

1. Create a shortcut with the name “Eselsohr”, and turn on “Show in Share Sheet” in its details.
2. In the action “Receive … from Share Sheet”, which the shortcut now contains, choose only “URLs”.
3. Add the action “URL Encode” for the shortcut input.
4. Add the action “Open URLs”, and enter `LINK?url=`, directly followed by the variable “URL Encoded Text”.
5. Add the action “Nothing”. Otherwise, a website that starts the shortcut by its name could receive its output, which might contain your link.

To save a page, choose “Eselsohr” in the share menu, and press “Add” on the page that opens.
Don’t share the shortcut itself, because it contains your link.

## Chrome and Firefox on a computer

1. In the settings of Chrome, choose “Search engine”, “Manage search engines and site search”, and “Add” under “Site search”. In those of Firefox, choose “Search” and “Add search engine”.
2. Enter “Eselsohr” as the name, `LINK?url=%s` as the URL, and `e` as the shortcut or keyword.

To save a page, write `e` and a space in front of its address in the address bar, press Enter, and then “Add”.

## Other applications

An application only has to open `LINK?url=`, followed by the encoded address of the web page, and maybe `&title=` and its encoded title.

## Why there is no bookmarklet

A bookmarklet runs inside the page that you want to save, so this website could read your link.
The phone or the browser opens the address itself instead, which the website can’t see.
