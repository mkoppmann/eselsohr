# Proposal

## Why

Eselsohr 2 is meant to show object-capability ideas, but parts of its code still hide the authority they use.
With `effectful`, a function asks for the Store through a constraint on its type, and whichever handler of that type is in scope answers.
The caller never hands it over, and two Stores of the same type need extra labels.
Some modules also reach for the host on their own: the runtime picks the clock, the storage adapter its random generator, and `loadConfig` looks into the file system.

In Bluefin, an effect is a value that the caller passes as an argument, which follows the object-capability model more directly.
This change moves the replacement from `effectful` to Bluefin and applies the same rule to modules: an import gives no authority, and a function has only what its caller passes to it.

## What Changes

- Replace `effectful-core` with `bluefin`, pinned through a deliberate freeze update.
- Turn the Store interfaces into capability values.
  Presenting a bearer yields the ones bound to it, and they end with the request.
- Handle requests without unrestricted IO, which remains in a small bridge to Warp.
- Let the executable choose the clock, the random generator, the environment, and the directories, and pass them down.
- Export only what other modules need, and let HLint reject imports that bypass these rules.

## Capabilities

### New Capabilities

- `module-authority`: how modules receive, pass on, and limit authority, and what checks this.

### Modified Capabilities

- `application-store`: the interfaces are capabilities that are passed as arguments and end with their request, and the binding takes its clock and its identifier generator from the executable.
- `development-workflow`: HLint also checks the restrictions of the module rules.

## Non-goals

- New features, or changes to responses, the operation policy, the schema, or the sealed requests of D3.
- Moving the inside of the storage adapter into `Eff`, see [module-authority](../../decisions/module-authority.md).
- General clock or random capabilities for application code, which has no use for them.
- Containing malicious code, which neither Bluefin nor these rules can do.

## Dependencies and approval gates

Builds on the parts of `add-manual-bookmark-web` that exist already.
The remaining tasks of that change, and every later change with application code, build on this one.
Both changes edit the same modules, so only one of them is worked on at a time.

The author decided on Bluefin and on object-capability rules for modules.
How far these rules reach into the storage adapter is an [open decision](../../decisions/module-authority.md).
D3 stays as it is.

## Impact

- `Eselsohr.Store`, `Eselsohr.Store.Runtime`, the web handlers and the server, `Eselsohr.Config`, `Main`, and their tests.
- The clock and random parameters of the storage adapter; its transactions and SQL stay unchanged.
- `cabal-v2.project`, its freeze file, and the Cabal file.
- A lint configuration for `v2/`, used by `scripts/check.sh`.
