# Limits for fetching titles

How much may Eselsohr spend on fetching the title of one website?

| Limit | Assumption | Reason or consequence |
| --- | --- | --- |
| Redirects | 5 | The plan proposed 3. A shortened link to `http://example.org` needs four if the site first redirects to HTTPS, then to `www`, and then to the article. |
| Time | 5 seconds for DNS, all redirects, and the body | The holder waits this long for the response to the form if a site doesn’t answer. |
| Addresses of a website | 32 | A name server can return thousands, and each costs a check and an attempt to connect. |
| Time for each address | 1 second to accept a connection, except for the last address of a website | An address that doesn’t answer leaves time for the others. |
| Response headers | 100 of up to 16 KiB each | `http-client` allows 4 KiB by default, which a long content security policy can exceed. |
| Body | 1 MiB, before and after decompression | The title is near the start of most pages, but some large sites seem to send several hundred kilobytes of scripts first. |
| Fetches at once | 8 for the whole server | Each one takes up to 2 MiB and a connection. If all are taken, an addition behaves as if the fetch had failed. |
| Lookups at once | 8 for the whole server | A lookup can outlast its fetch, because nothing interrupts it. |

- Constants: these numbers, the same for every installation.
- Operator: a variable for each of them, or for some.

Assumption: constants.
A failed fetch costs only the title, which the holder can enter, and nobody has asked for other values.

Changing a number later changes one constant and a sentence in the spec, and a variable costs an entry in the configuration.

Relied on by: the change [add-restricted-metadata-fetch](../changes/add-restricted-metadata-fetch/design.md#limits); so far, `Eselsohr.Fetch.Visit` uses the number of redirects, and `Eselsohr.Fetch.Connect` the number of addresses, the time for each one, and the number of lookups.
