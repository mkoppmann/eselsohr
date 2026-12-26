# Direct dependency on os-string

Should Eselsohr depend on the package `os-string` directly?

- Yes: we take the bytes out of an `OsPath` with its constructor.
- No: paths go through `String` wherever we call SQLite or a function of `unix`, as with `FilePath`.

Assumption: yes.
`unix` takes a `PosixPath` and SQLite bytes, and only `os-string` exports the constructor that connects them with `OsPath`.
The package adds no code, because `filepath`, `directory`, and `unix` already use it, GHC contains it, and the freeze file pins it.

Changing it later costs the conversion in the modules that import `System.OsString`.

Relied on by: the storage of collections, which opens paths that aren’t UTF-8, the settings, and the Unix socket.
