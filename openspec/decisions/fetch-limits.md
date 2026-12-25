# Limits for fetching titles

How much may Eselsohr spend on fetching the title of one website?

| Limit | Assumption | Reason or consequence |
| --- | --- | --- |
| Redirects | 5 | The plan proposed 3. A shortened link to `http://example.org` needs four if the site first redirects to HTTPS, then to `www`, and then to the article. |
| Time | 5 seconds for DNS, all redirects, and the body | The holder waits this long for the response to the form if a site doesn’t answer. |
| Addresses of a website | 32 | A name server can return thousands, and each costs a check and an attempt to connect. |
| Time for each address | 1 second to accept a connection, except for the last address of a website | An address that doesn’t answer leaves time for the others. |
| Response headers | 100 of up to 16 KiB each | `http-client` allows 4 KiB by default, which a long content security policy can exceed. |
| Everything before the body | 64 KiB, with the TLS handshake | With only the previous limit, a response could keep 1.6 MiB of headers in memory, and any amount with early hints. Many short hints take about 70 times their size in memory, so this is 4.5 MB. Node.js accepts 16 KiB of headers by default. |
| Body | 1 MiB, and the title of a longer page is taken from this part | The title is near the start of most pages, but some large sites seem to send several hundred kilobytes of scripts first. |
| Memory | 32 MiB for each fetch, including what is free again | The libraries can need many times the size of what a website sends. A long page takes about 6 MiB with TLS, and each redirect about 3. A page of 1 MiB exceeds this if it arrives in TLS records of less than about 600 bytes, or in chunks of less than 40 without TLS, and gets no title. |
| Fetches at once | 8 for the whole server | Each one takes a connection and memory up to its limit. If all are taken, an addition behaves as if the fetch had failed. |
| Fetches of one link | No limit | Whoever may add articles can cause any number of requests, eight at once. A stored URL takes no place of the collection, so its quota doesn’t end them. With a slow website, one link can take all eight places, and all other additions without a title then get the host as one. |
| Lookups at once | 8 for the whole server | A lookup can outlast its fetch, because nothing interrupts it. |

The limits before the body are checked after each chunk, so a website can exceed them by up to 8 KiB, or 16 KiB with TLS, and the one of the body by twice as much.

- Constants: these numbers, the same for every installation.
- Operator: a variable for each of them, or for some.

Assumption: constants.
A failed fetch costs only the title, which the host replaces, and nobody has asked for other values.

Changing a number later changes one constant and a sentence in the spec, and a variable costs an entry in the configuration.

Relied on by: the change [add-restricted-metadata-fetch](../changes/archive/2026-12-25-add-restricted-metadata-fetch/design.md#limits); `Eselsohr.Fetch.Visit` uses the number of redirects, `Eselsohr.Fetch.Connect` the number of addresses, the time for each one, and the number of lookups and fetches, and `Eselsohr.Fetch.Http` the time, the limits before the body, the one of the body, and the memory.
