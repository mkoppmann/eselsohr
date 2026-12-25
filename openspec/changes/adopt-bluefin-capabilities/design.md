# Design

## Context

Before this change, application functions used the Store through three effects of `effectful`, whose runners took a `Binding` of one bearer, the collections directory, and the host clock.
`Eselsohr.Web.Server` handled each request in `IO`, constructed the binding, and called `runEff` for the Store.
The archived `add-scoped-store-effects` chose `effectful` for teaching and kept records and function arguments as the simplicity benchmark.
It also put the clock into the binding, which stays.

Some modules also took authority that their callers didn’t see:

| Where | Authority |
| --- | --- |
| `bindPresented` in `Eselsohr.Store.Runtime` | picked `getCurrentTime` |
| `resolveDirectory` in the same module | opened any directory path, and the web library could import it |
| `randomArticleId` and `createCollection` in the storage adapter | called `getRandomBytes` |
| `loadConfig` in `Eselsohr.Config` | received the environment lookup, but called `doesDirectoryExist` itself |
| Request handling in `Eselsohr.Web.Server` | ran in `IO` |
| Exports of `Eselsohr.Store.Runtime` | showed the fields of `Binding` and the result translations to the web library, although only tests used them |

No module held top-level mutable state or used `unsafePerformIO`.

## Goals / Non-Goals

**Goals:**

- The type of a function shows the authority it receives, and its caller decides about it.
- Request handling can reach only what the presented bearer allows.
- Mistakes against these rules fail the build or the lint check where that is feasible.

**Non-Goals:**

- Separate types for every permission of a bearer: the protected operation checks these, because they can change between two requests.
- A framework for modules or dependency injection.
- Isolation of a compromised process.

## Decisions

### Bluefin instead of effectful

The author chose Bluefin, because its capabilities are ordinary values.
A function receives the Store of one bearer as an argument, and passing on fewer or narrower values is how authority is reduced.
`effectful` expresses the same restriction as a constraint, which the nearest handler of that type satisfies.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Effects | `effectful`; records of functions in `IO` | Bluefin. Records in `IO` also pass authority as values, but every function that uses one can then run arbitrary IO, and nothing ends their lifetime. Bluefin adds `Eff es` without `IOE`, whose code can’t take a capability out of its scope, apart from the bypasses named under [Enforcement](#enforcement). The costs are longer signatures, an instance per capability type, and an API that is still changing. |
| Capability types | Bluefin’s built-in ones; own records | Own records for the Store, and `Yield Text` for operator messages. |

Pin `bluefin` 0.10.1.0 and move the index state to at least 2026-09-25T15:21:54Z, when it was uploaded.
Since 0.10, the types of `Bluefin.Capability` are the canonical ones, and Bluefin’s author plans to support this interface in the future.

A trial port compiled with GHC 9.10.3 on x86-64 Linux.
All test suites passed after the swap of the library, and the web suite passed after request handling had moved out of `IO`; the SQLite suite was not ported to this second step.
In the freeze file, `bluefin` and `bluefin-internal` replaced `effectful-core` and `strict-mutable-base`, and no other version changed.
Apple Silicon macOS and HLS were not tried.

### Rules for modules

1. An import gives no authority.
   An export is pure or takes the authority it uses as an argument.
2. `IOE` and a result in `IO` stand for all authority of the process.
   Only `Main` and the adapters may use them: `Eselsohr.Store.SQLite` and `Eselsohr.Store.Runtime` with their submodules, `Eselsohr.Web.Server`, and later the network handler of `add-restricted-metadata-fetch`.
   An `IO` action as an argument is narrow, because the callee can only run it.
3. `Main` chooses the clock, the random generator, the environment, the directories, and the log.
4. A caller passes on only what the function uses.
   The page handler receives the two readers and not the writer.
5. A module exports what its callers need.
   A capability’s constructor may be public, since a new capability can only contain what its creator already holds, which is also how a narrower one is built.
   `CollectionDirectory`, `CollectionHost`, bearers, and sealed requests stay opaque, because later code relies on their origin.
6. No top-level mutable state, `unsafePerformIO`, `unsafeCoerce`, or `oneWayCoercibleTrustMe`.

The rules cover the libraries and the executable.
Test suites choose their own clocks, files, and generators.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Parameters of a module | function arguments; Backpack signatures | Arguments. Backpack fixes the authority of a module when it is built, but the directory and the bearer are only known at runtime. |
| A single action such as a file check | an argument in `Eff es`; a capability type per action | An argument. A type pays off when several functions share it. |
| Storage adapter | stays in `IO` and `Tx`; moves to `Eff` | Stays, see [Reach of the rules](#reach-of-the-rules). It receives its directory, clock, and generator as arguments. |

### Reach of the rules

The storage adapter keeps `IO` and its transaction types inside, and receives the directory, the clock, and the random generator as arguments.
Application code and the handling of a request use Bluefin capabilities.
The author decided to continue with this boundary for now and may come back to it.

The alternative is an adapter that also runs in `Eff`, with the connection and the transaction as capabilities.
Its transaction types would have to stay either way, because they seal a checked request more strictly than Bluefin’s scopes do, see [below](#the-sealed-requests-of-d3-stay), and its rollback and cancellation are tested in their current form.
Moving it later means another port of the adapter and its tests, and changes to the runtime and `Main`, but none to application or web code.

### Store capabilities

Each capability is a record of its operations, and a function per operation widens its scope to the one of the caller:

```haskell
newtype ArticleReader e = ArticleReader
    { listArticlesImpl :: ArticleSelection -> Eff e (Either ReadFailure [Revised Article])
    }
    deriving stock (Generic)
    deriving (Handle) via OneWayCoercibleHandle ArticleReader

instance (e <: es) => OneWayCoercible (ArticleReader e) (ArticleReader es) where
    oneWayCoercibleImpl = gOneWayCoercible

listArticles :: (e <: es) => ArticleReader e -> ArticleSelection -> Eff es (Either ReadFailure [Revised Article])
listArticles = listArticlesImpl . mapHandle
```

`GrantReader` and `ArticleWriter` follow the same pattern.
Application functions name what they use, and `es` offers nothing else:

```haskell
showPage :: (e1 <: es, e2 <: es) => GrantReader e1 -> ArticleReader e2 -> Eff es PageOutcome
```

Every operation still performs one complete protected operation and takes no action as an argument.

### A bearer yields its capabilities

The web component receives one capability, which turns the text of a bearer into the capabilities of its grant, or into nothing if the text is malformed:

```haskell
present :: Collections e -> Text -> Maybe (Presented e)

data Presented e = Presented
    { presentedCollection :: CollectionId
    , presentedGrant :: GrantReader e
    , presentedReader :: ArticleReader e
    , presentedWriter :: ArticleWriter e
    }
```

`presentedCollection` only serves operator messages.
`present` opens no file and authorizes nothing, so the grant’s permissions are still checked by each protected operation, and the result can’t reveal whether a collection exists.

The runtime builds it for one request:

```haskell
withHost :: (e1 <: es) => IOE e1 -> CollectionHost -> (forall e. Collections e -> Eff (e :& es) a) -> Eff es a
withHost io host use = useImplIn use $ Collections (fmap (bound io host) . parsed)

data CollectionHost = CollectionHost
    { hostDirectory :: CollectionDirectory
    , hostClock :: IO UTCTime
    , hostRandomBytes :: Int -> IO ByteString
    }
```

`bound` fills the three records from the protected operations, and `parsed` is `parseBearer` without its error.
The constructor of `CollectionHost` is exported by `Eselsohr.Store.Runtime.Host`, which only `Main`, `Eselsohr.Store.Runtime`, and tests import; for the web component the type is opaque.
Runners for a single capability disappear, and the tests use `withHost` like the server does.

### A bridge to Warp

Warp calls the application in `IO` and from several threads, while the state behind an `Eff` computation must not be shared between threads.
The bridge therefore starts a computation of its own for each request:

```haskell
application :: (Text -> IO ()) -> CollectionHost -> Application
application logMessage host = withSecurityHeaders $ \request respond -> do
    response <- runEff $ \io ->
        withHost io host $ \collections ->
            forEach
                (\messages -> answer collections messages (effIO io (getRequestBodyChunk request)) request)
                (effIO io . logMessage)
    respond response

answer :: (e1 <: es, e2 <: es) => Collections e1 -> Yield Text e2 -> Eff es ByteString -> Request -> Eff es Response
```

`runEff` gives no new authority, since its caller already runs in `IO`.
A single `runEff` in `Main` was tried with `withEffToIOCloneHandle` around the server.
This clones the state once and not per request, so all requests would share it.

`answer` and everything below it live in a module of their own, `Eselsohr.Web.Answer`, which doesn’t use `IO`.
It receives the action that reads the next chunk of the body and a stream for operator messages.
Warp’s own hooks for exceptions and startup keep their `Text -> IO ()`.

A `Response` can carry authority although it is built by a pure function: `responseFile` lets Warp read any path, and `responseStream` and `responseRaw` run an `IO` action.
`answer` therefore builds responses from values only.

### Authority from the executable

`Main` depends on `sqlite-internal` already, so it opens the collections directory with `mkCollectionDirectory`, and `resolveDirectory` disappears.
It passes `getCurrentTime` and `getRandomBytes` on, so `crypton` becomes a dependency of the executable instead of the adapter.
`createCollection` still draws the identifiers and the secret itself, but from the generator it receives:

```haskell
createCollection :: (Int -> IO ByteString) -> CollectionDirectory -> IO (Either CreateError Bearer)
randomArticleId :: (Int -> IO ByteString) -> IO ArticleId
```

`Internal.Random` keeps setting the version and variant bits of a UUID, with the generator as its argument.
This replaces the decision of `add-manual-bookmark-web` to keep the generator inside the creation module: an import would otherwise give randomness, and tests couldn’t replace it.
A wrong generator would weaken every new bearer, so `Main` is the only production code that names one.

`loadConfig` receives the lookup of a variable and the check of a directory:

```haskell
loadConfig :: (String -> Eff es (Maybe String)) -> (FilePath -> Eff es Bool) -> Eff es (Either ConfigError Config)
```

### The sealed requests of D3 stay

Bluefin’s scopes don’t replace the transaction parameter of the sealed requests.
If two transactions were Bluefin capabilities, both could be widened to a common scope, and a request checked in one could then be executed in the other; a small test program that does this compiled.
The nominal parameter of `ReadTx` and `WriteTx` rejects exactly that, so both stay as they are.

### Enforcement

| Rule | Check |
| --- | --- |
| No IO outside `Main` and the adapters | types, for functions in `Eff es` without `IOE`; HLint restricts the names `IO`, `IOE`, `MonadIO`, `liftIO`, `Application`, `Middleware`, `StreamingBody`, `runEff`, `runEff_`, and `rethrowIO`, and the modules `Bluefin.IO`, `Bluefin.CloneableHandle`, `Bluefin.System.IO`, and `Network.Wai.Handler.Warp`; the libraries and the executable are built with `-Werror=missing-signatures` and `-Werror=partial-type-signatures`, because HLint only sees `IO` that is written down; review of `IO` inside the body of a function |
| Clock, generator, environment, directories, and log come from `Main` | HLint restricts the functions that read the first four, the module `Paths_eselsohr_v2`, the handles of the standard output and error, and the functions that write to them; review of SQL, whose functions also read the clock and random bytes, of `printf`, which also formats text, and of functions that measure a duration, such as `getMonotonicTime`, with which the adapter limits its wait for a lock |
| A capability ends with its request | types; code with `IOE` could still turn an operation into a plain `IO` action, so the bridge is reviewed |
| No storage access from web code | `build-depends` of the components |
| No bypass of Bluefin’s scopes | `bluefin-internal` is no direct dependency; HLint forbids `Unsafe.Coerce`, `Type.Reflection.Unsafe`, `oneWayCoercibleTrustMe`, and the modules `Bluefin.Capability.AskCapability`, `Bluefin.HandleReader`, and `Bluefin.GadtEffect`; the libraries and the executable are built with `-Werror=orphans`; review of `OneWayCoercible` and handwritten `Generic` instances |
| No effects in pure code | HLint forbids `System.IO.Unsafe`, `GHC.Base`, `GHC.Exts`, `GHC.IO`, `GHC.IO.Unsafe`, `Control.Monad.ST.Unsafe`, `Control.Monad.ST.Lazy.Unsafe`, `Foreign.Marshal.Unsafe`, `Data.ByteString.Internal`, `Data.ByteString.Builder.Internal`, `Data.ByteString.Builder.Prim.Internal`, `Data.ByteString.Unsafe`, `Data.Text.Internal.Unsafe`, `Data.Text.Unsafe`, and `Debug.Trace`, and the functions `encodeWith` and `decodeWith` of `System.OsPath`; the libraries and the executable are built with `NoForeignFunctionInterface` |
| Responses are built from values | HLint forbids `responseFile`, `responseStream`, `responseRaw`, and `Network.Wai.Internal` |
| Web code can’t construct a `CollectionHost` | HLint restricts `Eselsohr.Store.Runtime.Host` to `Main` and `Eselsohr.Store.Runtime` |
| Only the needed capabilities are passed on, narrow exports, no top-level state | review |

The restrictions belong in `v2/.hlint.yaml`, because a file in the root would also apply to the legacy code.
HLint doesn’t find it there by itself, so `scripts/check.sh` runs `hlint` a second time with `--hint`, for everything in `v2/` except the tests.
The first run keeps checking all of it with the default hints.
The second run also reports what a comment in a module ignores, and it forbids three kinds of pragmas: `CPP`, which can hide code from HLint, and `OPTIONS_GHC` and `ForeignFunctionInterface`, which can turn off the checks of GHC.

The modules with functions that take an `IOE` are restricted because not all of these evaluate it.
`effIO` does, but `withEffToIO_` runs any IO when it is given `undefined`, and a handler that did this compiled and created a directory during a GET request.
In `Bluefin.System.IO`, a file handle contains an `IOE`, and `unsafeWithHandle` runs any IO with it.

`encodeWith` and `decodeWith` are pure functions that run the IO inside the `TextEncoding` they receive, and a web module that wrote a file this way compiled.
The version comes from `PackageInfo_eselsohr_v2`, because Cabal’s older module `Paths_eselsohr_v2` also exports functions that read environment variables.

The entries about Bluefin’s scopes come from attempts to use a reader after its scope, which compiled without unrestricted IO.
`localCapability` and its older name `localHandle` can replace a capability of a longer scope with one of a shorter scope, and an orphan instance of `:>`, the class behind `<:`, turns the check off for every module that imports it.
`mapHandle` doesn’t evaluate the instance it relies on, so GHC accepts a wrong `OneWayCoercible` instance, and only a review finds it.

## Risks / Trade-offs

- [Bluefin’s API is still changing] → The version is pinned, and only the Store, the runtime, the server, and `Main` use more of it than `Eff` and `<:`.
- [Longer signatures with a scope per capability] → Handlers take at most three capabilities; group them as `Presented` does before a fourth is added.
- [A capability looks like current authority] → It is not: every operation reloads the grants in its own transaction.
- [The lint configuration needs an entry for each new source of authority] → A change that adds a dependency with IO adds its restriction, and the review checks it.
- [The port touches the modules of open feature work] → It comes before the next feature, as one task at a time.

## Open Questions

None.
