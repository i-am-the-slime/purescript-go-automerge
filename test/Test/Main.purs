module Test.Main where

import Prelude

import Automerge (changeText, Actor(..), ActorName(..), AutomergeError(..), ByteLength(..), ByteOffset(..), ChangeHash(..), Document, Edit(..), Heads(..), Message(..), Text(..), changes, commit, create, cursor, diff, fork, forkAt, heads, load, merge, resolve, save, setActor, splice, text, textAt, updateText, SyncMessage(..), newPeer, syncMessage, receiveSyncMessage)
import Control.Monad.Error.Class (throwError)
import Data.Array (length)
import Data.Array as Array
import Data.Foldable (for_)
import Data.DateTime.Instant as Instant
import Data.Either (Either(..), either)
import Data.Identity (Identity(..))
import Data.Maybe (Maybe(..), isJust)
import Data.Monoid (power)
import Data.Newtype (un)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple.Nested ((/\), type (/\))
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Now as Now
import Go.Bytes as Bytes
import Go.FilePath (FilePath(..))
import Go.OS (readFileBytes)
import Test.Exit (exit)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (defaultConfig, evalSpecT)
import Test.Spec.Summary (successful)

main :: Effect Unit
main = launchAff_ do
  results <- un Identity (evalSpecT (defaultConfig { exit = false }) [ consoleReporter ] specs)
  unless (successful results) (exit 1 # liftEffect)

specs :: Spec Unit
specs = describe "Automerge" do
  describe "a document" do
    it "takes a whole new text as one change by one actor" do
      doc <- draft "Hallo Welt"
      hash <- succeeds (changeText (ActorName "agent-k1") (Message "kürzer") (Text "Hallo") doc)
      (hash <#> const true) `shouldEqual` Just true
      same <- succeeds (changeText (ActorName "agent-k1") (Message "nichts") (Text "Hallo") doc)
      same `shouldEqual` Nothing
      text doc `shouldGive` Text "Hallo"
      history <- succeeds (changes doc)
      (history <#> _.actor) `shouldEqual` [ Named mark, Named (ActorName "agent-k1") ]

    it "holds the text it was created with" do
      doc <- draft "# Hallo"
      text doc `shouldGive` Text "# Hallo"

    it "survives a save and load with its history" do
      doc <- draft "# Hallo"
      edit agent (Message "Welt") { at: ByteOffset 7, delete: ByteLength 0, insert: Text " Welt" } doc
      bytes <- succeeds (save doc)
      loaded <- succeeds (load bytes)
      text loaded `shouldGive` Text "# Hallo Welt"
      history <- succeeds (changes loaded)
      (history <#> _.actor) `shouldEqual` [ Named mark, Named agent ]

    it "won't load bytes that aren't a document" do
      problem <- fails (load (Bytes.fromString "no automerge here"))
      case problem of
        NotADocument _ -> pure unit
        _ -> fail ("expected NotADocument, got " <> show problem)

  describe "actors" do
    it "each sign their own changes with their message" do
      doc <- draft "Es stimmt."
      edit agent (Message "Quelle gefragt") { at: ByteOffset 9, delete: ByteLength 0, insert: Text " (Quelle?)" } doc
      history <- succeeds (changes doc)
      (history <#> \change -> { actor: change.actor, message: change.message }) `shouldEqual`
        [ { actor: Named mark, message: Just (Message "First draft") }, { actor: Named agent, message: Just (Message "Quelle gefragt") } ]
      (history <#> _.sequence) `shouldEqual` [ 1, 1 ]

    it "need a name" do
      doc <- draft "x"
      setActor (ActorName "") doc `shouldFailWith` NamelessActor

    it "commit nothing when nothing changed" do
      doc <- draft "x"
      commit (Message "nothing") doc `shouldGive` Nothing

  describe "updateText" do
    it "only touches what changed" do
      doc <- draft "Der Hund schläft."
      before <- succeeds (heads doc)
      succeeds (setActor agent doc)
      succeeds (updateText (Text "Der Kater schläft.") doc)
      _ <- succeeds (commit (Message "Kater") doc)
      after <- succeeds (heads doc)
      diff before after doc `shouldGive`
        [ Deleted { at: ByteOffset 4, text: Text "Hund", by: [ Named agent ] }
        , Inserted { at: ByteOffset 4, text: Text "Kater", by: Named agent }
        ]

  describe "versions" do
    it "show the text as it was" do
      doc <- draft "eins"
      first <- succeeds (heads doc)
      edit agent (Message "zwei") { at: ByteOffset 4, delete: ByteLength 0, insert: Text " zwei" } doc
      textAt first doc `shouldGive` Text "eins"
      text doc `shouldGive` Text "eins zwei"

    it "fork at an old version" do
      doc <- draft "eins"
      first <- succeeds (heads doc)
      edit agent (Message "zwei") { at: ByteOffset 4, delete: ByteLength 0, insert: Text " zwei" } doc
      old <- succeeds (forkAt first doc)
      text old `shouldGive` Text "eins"

    it "merge concurrent edits of the same text" do
      doc <- draft "Anfang. Ende."
      theirs <- succeeds (fork doc)
      edit agent (Message "Mitte") { at: ByteOffset 8, delete: ByteLength 0, insert: Text "Mitte. " } theirs
      edit mark (Message "Schluss") { at: ByteOffset 8, delete: ByteLength 5, insert: Text "Schluss." } doc
      succeeds (merge theirs doc)
      text doc `shouldGive` Text "Anfang. Mitte. Schluss."
      merged <- succeeds (heads doc)
      length (un Heads merged) `shouldEqual` 2

    it "fork at a version after a merge, where two changes build on the same one" do
      doc <- draft "Anfang. Ende."
      theirs <- succeeds (fork doc)
      edit agent (Message "Mitte") { at: ByteOffset 8, delete: ByteLength 0, insert: Text "Mitte. " } theirs
      edit mark (Message "Schluss") { at: ByteOffset 8, delete: ByteLength 5, insert: Text "Schluss." } doc
      succeeds (merge theirs doc)
      edit mark (Message "Punkt") { at: ByteOffset 0, delete: ByteLength 0, insert: Text "> " } doc
      latest <- succeeds (heads doc)
      edit agent (Message "danach") { at: ByteOffset 0, delete: ByteLength 2, insert: Text "" } doc
      old <- succeeds (forkAt latest doc)
      text old `shouldGive` Text "> Anfang. Mitte. Schluss."

    it "name changes the document doesn't have" do
      doc <- draft "x"
      textAt (Heads [ ChangeHash unknown ]) doc `shouldFailWith` UnknownChange (ChangeHash unknown)

  describe "sync" do
    it "brings two copies edited at the same time to the same text, message by message" do
      server <- draft "Anfang. Ende."
      page <- succeeds (fork server)
      edit agent (Message "Mitte") { at: ByteOffset 8, delete: ByteLength 0, insert: Text "Mitte. Ümlaut 🗂 " } server
      edit mark (Message "Schluss") { at: ByteOffset 8, delete: ByteLength 5, insert: Text "Schluss." } page
      toPage <- succeeds newPeer
      toServer <- succeeds newPeer
      exchanged <- syncUntilQuiet { from: server, to: page, peerOfFrom: toPage, peerOfTo: toServer } 0
      text server `shouldGive` Text "Anfang. Mitte. Ümlaut 🗂 Schluss."
      text page `shouldGive` Text "Anfang. Mitte. Ümlaut 🗂 Schluss."
      (exchanged < 10) `shouldEqual` true

    it "has nothing to say once the peer has everything and hasn't answered yet" do
      server <- draft "Text"
      peer <- succeeds newPeer
      first <- succeeds (syncMessage peer server)
      second <- succeeds (syncMessage peer server)
      { first: isJust first, second: isJust second } `shouldEqual` { first: true, second: false }

    it "won't take bytes that aren't a sync message" do
      server <- draft "Text"
      peer <- succeeds newPeer
      problem <- fails (receiveSyncMessage peer (SyncMessage (Bytes.fromString "kein Protokoll")) server)
      case problem of
        UnreadableSyncMessage _ -> pure unit
        other -> fail ("expected an unreadable sync message, got " <> show other)

  describe "diff" do
    it "says who inserted and who deleted what" do
      doc <- draft "Anfang. Ende."
      start <- succeeds (heads doc)
      theirs <- succeeds (fork doc)
      edit agent (Message "Mitte") { at: ByteOffset 8, delete: ByteLength 0, insert: Text "Mitte. " } theirs
      edit mark (Message "Schluss") { at: ByteOffset 8, delete: ByteLength 5, insert: Text "Schluss." } doc
      succeeds (merge theirs doc)
      now <- succeeds (heads doc)
      diff start now doc `shouldGive`
        [ Deleted { at: ByteOffset 8, text: Text "Ende.", by: [ Named mark ] }
        , Inserted { at: ByteOffset 8, text: Text "Mitte. ", by: Named agent }
        , Inserted { at: ByteOffset 15, text: Text "Schluss.", by: Named mark }
        ]

    it "works across a merge, where two changes build on the same one" do
      doc <- draft "Anfang. Ende."
      theirs <- succeeds (fork doc)
      edit agent (Message "Mitte") { at: ByteOffset 8, delete: ByteLength 0, insert: Text "Mitte. " } theirs
      edit mark (Message "Schluss") { at: ByteOffset 8, delete: ByteLength 5, insert: Text "Schluss." } doc
      succeeds (merge theirs doc)
      start <- succeeds (heads doc)
      edit agent (Message "weg") { at: ByteOffset 0, delete: ByteLength 8, insert: Text "" } doc
      now <- succeeds (heads doc)
      diff start now doc `shouldGive` [ Deleted { at: ByteOffset 0, text: Text "Anfang. ", by: [ Named agent ] } ]

    it "works on a history with merges and forks where Automerge's own fork_at gives up (MissingOps)" do
      bytes <- readFileBytes (FilePath "test/fixtures/merged-history.automerge") # liftEffect >>= either (const (throwError (error "fixture missing"))) pure
      doc <- succeeds (load bytes)
      now <- succeeds (heads doc)
      changed <- succeeds (diff (Heads [ ChangeHash "a8f3f47b02af39717f037ed80529fa3184d7d030fa74ed9a16570ec86b4e44d3" ]) now doc)
      (length changed > 0) `shouldEqual` true

    it "names everyone who deleted the same text concurrently" do
      doc <- draft "Ja. Nein. Vielleicht."
      start <- succeeds (heads doc)
      theirs <- succeeds (fork doc)
      edit agent (Message "kein Nein") { at: ByteOffset 4, delete: ByteLength 6, insert: Text "" } theirs
      edit mark (Message "auch kein Nein") { at: ByteOffset 4, delete: ByteLength 6, insert: Text "" } doc
      succeeds (merge theirs doc)
      now <- succeeds (heads doc)
      diff start now doc `shouldGive`
        [ Deleted { at: ByteOffset 4, text: Text "Nein. ", by: [ Named mark, Named agent ] } ]

    it "stays fast for a big paste and says who pasted it" do
      doc <- draft "Anfang. Ende."
      start <- succeeds (heads doc)
      edit agent (Message "eingefügt") { at: ByteOffset 8, delete: ByteLength 0, insert: Text bigText } doc
      now <- succeeds (heads doc)
      changed /\ took <- timed (succeeds (diff start now doc))
      changed `shouldEqual` [ Inserted { at: ByteOffset 8, text: Text bigText, by: Named agent } ]
      took `shouldBeUnder` Milliseconds 2000.0

    it "stays fast for a big deletion and says who deleted it" do
      doc <- draft bigText
      start <- succeeds (heads doc)
      edit agent (Message "alles weg") { at: ByteOffset 0, delete: ByteLength (Bytes.sizeInt (Bytes.fromString bigText)), insert: Text "" } doc
      now <- succeeds (heads doc)
      changed /\ took <- timed (succeeds (diff start now doc))
      changed `shouldEqual` [ Deleted { at: ByteOffset 0, text: Text bigText, by: [ Named agent ] } ]
      took `shouldBeUnder` Milliseconds 2000.0

    it "stays fast over a long history of small edits and deletions, from an early version" do
      doc <- draft (power "Ein Satz, der bleibt. " 200)
      start <- succeeds (heads doc)
      for_ (Array.range 1 400) \round -> edit (if round `mod` 2 == 0 then agent else mark) (Message "klein") { at: ByteOffset (round * 7), delete: ByteLength 3, insert: Text "neu" } doc
      now <- succeeds (heads doc)
      changed /\ took <- timed (succeeds (diff start now doc))
      (length changed > 0) `shouldEqual` true
      took `shouldBeUnder` Milliseconds 100.0
      again /\ tookAgain <- timed (succeeds (diff start now doc))
      again `shouldEqual` changed
      tookAgain `shouldBeUnder` Milliseconds 5.0

    it "is empty between a version and itself" do
      doc <- draft "x"
      version <- succeeds (heads doc)
      diff version version doc `shouldGive` []

  describe "cursors" do
    it "stay with their character when text is inserted before it" do
      doc <- draft "Ein Satz."
      atSatz <- succeeds (cursor (ByteOffset 4) doc)
      edit agent (Message "davor") { at: ByteOffset 0, delete: ByteLength 0, insert: Text "Noch " } doc
      resolve atSatz doc `shouldGive` ByteOffset 9

    it "stay put when text is inserted after it" do
      doc <- draft "Ein Satz."
      atSatz <- succeeds (cursor (ByteOffset 4) doc)
      edit agent (Message "danach") { at: ByteOffset 9, delete: ByteLength 0, insert: Text " Noch einer." } doc
      resolve atSatz doc `shouldGive` ByteOffset 4

    it "survive concurrent edits and a merge" do
      doc <- draft "Ein Satz."
      atSatz <- succeeds (cursor (ByteOffset 4) doc)
      theirs <- succeeds (fork doc)
      edit agent (Message "davor") { at: ByteOffset 0, delete: ByteLength 0, insert: Text "Noch " } theirs
      succeeds (merge theirs doc)
      resolve atSatz doc `shouldGive` ByteOffset 9

    it "at the end stay at the end" do
      doc <- draft "Ende"
      atEnd <- succeeds (cursor (ByteOffset 4) doc)
      edit agent (Message "mehr") { at: ByteOffset 4, delete: ByteLength 0, insert: Text "!" } doc
      resolve atEnd doc `shouldGive` ByteOffset 5

  describe "offsets" do
    it "count UTF-8 bytes" do
      doc <- draft "ü€😀!"
      edit agent (Message "nach dem Smiley") { at: ByteOffset 9, delete: ByteLength 0, insert: Text "?" } doc
      text doc `shouldGive` Text "ü€😀?!"
      atBang <- succeeds (cursor (ByteOffset 10) doc)
      edit agent (Message "vorne") { at: ByteOffset 0, delete: ByteLength 2, insert: Text "ue" } doc
      resolve atBang doc `shouldGive` ByteOffset 10

    it "report the bytes in a diff" do
      doc <- draft "ü€😀!"
      before <- succeeds (heads doc)
      edit agent (Message "Euro weg") { at: ByteOffset 2, delete: ByteLength 3, insert: Text "" } doc
      after <- succeeds (heads doc)
      diff before after doc `shouldGive` [ Deleted { at: ByteOffset 2, text: Text "€", by: [ Named agent ] } ]

    it "can't split a character" do
      doc <- draft "ü€"
      splice { at: ByteOffset 1, delete: ByteLength 0, insert: Text "x" } doc
        `shouldFailWith` NotACharacterBoundary (ByteOffset 1)

    it "can't point past the end" do
      doc <- draft "kurz"
      splice { at: ByteOffset 2, delete: ByteLength 10, insert: Text "" } doc
        `shouldFailWith` OutOfRange (ByteOffset 12)

    it "won't store half a surrogate pair" do
      doc <- draft "kurz"
      updateText (Text "\xD83D") doc `shouldFailWith` NotUtf8
  where
  mark = ActorName "Mark"
  agent = ActorName "agent-of-note-3"
  unknown = "0000000000000000000000000000000000000000000000000000000000000000"
  bigText = power "Ein Satz, der sich wiederholt. Grüße! 😀\n" 4000

-- | A document Mark started.
draft :: String -> Aff Document
draft source = succeeds (create (ActorName "Mark") (Message "First draft") (Text source))

-- | One committed splice by an actor.
edit :: ActorName -> Message -> _ -> Document -> Aff Unit
edit author message change doc = do
  succeeds (setActor author doc)
  succeeds (splice change doc)
  hash <- succeeds (commit message doc)
  unless (isJust hash) (fail "expected the edit to make a change")

-- | Both sides send what the other lacks until neither has anything left to say; how many
-- | messages that took.
syncUntilQuiet :: _ -> Int -> Aff Int
syncUntilQuiet sides sent = do
  outgoing <- succeeds (syncMessage sides.peerOfFrom sides.from)
  incoming <- succeeds (syncMessage sides.peerOfTo sides.to)
  case outgoing, incoming of
    Nothing, Nothing -> pure sent
    _, _ -> do
      for_ outgoing \message -> succeeds (receiveSyncMessage sides.peerOfTo message sides.to)
      for_ incoming \message -> succeeds (receiveSyncMessage sides.peerOfFrom message sides.from)
      syncUntilQuiet sides (sent + 1)

-- | An action with how long it took.
timed :: forall a. Aff a -> Aff (a /\ Milliseconds)
timed action = do
  started <- Now.now # liftEffect
  result <- action
  finished <- Now.now # liftEffect
  pure (result /\ Instant.diff finished started)

shouldBeUnder :: Milliseconds -> Milliseconds -> Aff Unit
shouldBeUnder took limit = unless (took < limit) (fail ("took " <> show took <> ", more than " <> show limit))

succeeds :: forall a. Effect (Either AutomergeError a) -> Aff a
succeeds action = do
  result <- action # liftEffect
  case result of
    Right value -> pure value
    Left problem -> throwError (error (show problem))

fails :: forall a. Effect (Either AutomergeError a) -> Aff AutomergeError
fails action = do
  result <- action # liftEffect
  case result of
    Left problem -> pure problem
    Right _ -> throwError (error "expected a failure")

shouldGive :: forall a. Eq a => Show a => Effect (Either AutomergeError a) -> a -> Aff Unit
shouldGive action expected = do
  actual <- succeeds action
  actual `shouldEqual` expected

shouldFailWith :: forall a. Effect (Either AutomergeError a) -> AutomergeError -> Aff Unit
shouldFailWith action expected = do
  problem <- fails action
  problem `shouldEqual` expected
