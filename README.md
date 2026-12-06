# purescript-go-automerge

A text that you, your agents and the odd external editor all change at once, and that remembers
who changed what. It's an [Automerge](https://automerge.org) document holding one text, for
PureScript compiled to Go with [googoo](https://github.com/i-am-the-slime/iris-go-backend).

```purescript
import Automerge (ActorName(..), ByteLength(..), ByteOffset(..), Message(..), Text(..), commit, create, diff, heads, setActor, splice, text)

main :: Effect Unit
main = runExceptT edit >>= logShow
  where
  edit = do
    doc <- ExceptT (create (ActorName "Mark") (Message "First draft") (Text "Es stimmt."))
    draft <- ExceptT (heads doc)

    ExceptT (setActor (ActorName "agent-of-note-3") doc)
    ExceptT (splice { at: ByteOffset 9, delete: ByteLength 0, insert: Text " (Quelle?)" } doc)
    _ <- ExceptT (commit (Message "Asked for a source") doc)

    now <- ExceptT (heads doc)
    ExceptT (text doc) >>= logShow >>> liftEffect
    ExceptT (diff draft now doc) >>= logShow >>> liftEffect
```

```
"Es stimmt (Quelle?)."
[(Inserted { at: 9, by: (Named "agent-of-note-3"), text: " (Quelle?)" })]
(Right unit)
```

## What you can do

- **Write as someone.** `setActor`, then `splice` or `updateText` (hand it the whole new text and
  Automerge works out the smallest edit), then `commit` with a message. `changes` gives you every
  change with its actor, message and time.
- **Go back in time.** `heads` is the current version. `textAt` reads the text at any version,
  `forkAt` gives you a copy of it.
- **Edit in parallel.** `fork`, edit both, `merge`. Edits to different parts of the text both
  survive.
- **See who did what.** `diff` between two versions says what got inserted and deleted, and by whom.
  Deleted text comes with what it said.
- **Keep your place.** A `cursor` sticks to its character while text gets inserted or deleted
  around it, merges included. `resolve` tells you where it is now.

Every offset is in UTF-8 bytes, the same as markdown-rs's positions. An offset in the middle of
`ü` is a `NotACharacterBoundary` error. Nothing here throws or panics: everything that can fail
gives you an `Either AutomergeError`.

Reading the history (`heads`, `fork`, `diff`, …) or switching actors commits edits you haven't
committed yet, without a message. So commit first.

## Getting it

It links the Automerge Rust crate as a static library, so you need Rust next to Go:

```bash
cargo build --release --manifest-path rust/Cargo.toml
CGO_LDFLAGS="-L$PWD/rust/target/release" googoo run
```

When you rebuild the library, googoo and Go won't notice: delete `.spago/go/<package>/fingerprint`
and change `CGO_CFLAGS` (`./test.sh` uses the library's checksum), or `go clean -cache`.

## Go only

There are no `.js` files: this package only works with googoo's Go backend. The specs:

```bash
./test.sh
```
