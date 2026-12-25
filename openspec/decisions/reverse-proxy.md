# The documented reverse proxy

For which reverse proxy should the README contain a tested configuration?

- nginx: it limits the connections and requests of each client itself. A configuration that keeps bearers out of its logs has to change both the access log and the error log, and TLS certificates need another program, for which NixOS has options.
- Caddy: it gets certificates itself, and a configuration has a few lines. Limits for clients need a plugin such as [caddy-ratelimit](https://github.com/mholt/caddy-ratelimit), and with it a build of Caddy of one’s own.
- Both: two configurations, each with its test.

Assumption: nginx, because a public server needs these limits.
For any other proxy, the README lists what it has to do.

Changing it later costs a section of the README and a test, and nothing in Eselsohr itself.

Relied on by: the change [add-native-deployment](../changes/add-native-deployment/design.md#reverse-proxy).
