-- | An Automerge document holding one text, edited by several named actors, with its whole
-- | history: who changed what, when, and what the text looked like at any version.
-- |
-- |     doc <- create (ActorName "Mark") (Message "First draft") (Text "# Hi")
-- |
-- | Every offset is in UTF-8 bytes, like the positions markdown-rs gives.
module Automerge
  ( Document
  , Text(..)
  , ByteOffset(..)
  , ByteLength(..)
  , ActorName(..)
  , ActorId(..)
  , Actor(..)
  , Message(..)
  , ChangeHash(..)
  , Heads(..)
  , Cursor(..)
  , Change
  , Splice
  , Edit(..)
  , AutomergeError(..)
  , create
  , load
  , save
  , text
  , setActor
  , actor
  , splice
  , updateText
  , commit
  , changeText
  , heads
  , changes
  , textAt
  , fork
  , forkAt
  , merge
  , diff
  , cursor
  , resolve
  , Peer
  , SyncMessage(..)
  , newPeer
  , syncMessage
  , receiveSyncMessage
  ) where

import Prelude

import Data.DateTime.Instant (Instant, instant)
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (class Newtype, un)
import Data.Show.Generic (genericShow)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Go.Bytes (Bytes)

-- | A mutable Automerge document. Goroutines may share one: every call takes its lock.
foreign import data Document :: Type

-- | The document's text, e.g. the source of an .mdx file.
newtype Text = Text String

derive instance Newtype Text _
derive newtype instance Eq Text
derive newtype instance Ord Text
derive newtype instance Show Text

-- | A position in the text, counted in UTF-8 bytes. It must fall between two characters.
newtype ByteOffset = ByteOffset Int

derive instance Newtype ByteOffset _
derive newtype instance Eq ByteOffset
derive newtype instance Ord ByteOffset
derive newtype instance Show ByteOffset

-- | A length of text in UTF-8 bytes.
newtype ByteLength = ByteLength Int

derive instance Newtype ByteLength _
derive newtype instance Eq ByteLength
derive newtype instance Ord ByteLength
derive newtype instance Show ByteLength

-- | Who writes: "Mark", "agent-of-note-3", "external edit". The name is the actor's id.
newtype ActorName = ActorName String

derive instance Newtype ActorName _
derive newtype instance Eq ActorName
derive newtype instance Ord ActorName
derive newtype instance Show ActorName

-- | The hex id of an actor without a name, like the one a fork starts out with.
newtype ActorId = ActorId String

derive instance Newtype ActorId _
derive newtype instance Eq ActorId
derive newtype instance Ord ActorId
derive newtype instance Show ActorId

data Actor
  = Named ActorName
  | Unnamed ActorId

derive instance Eq Actor
derive instance Ord Actor
derive instance Generic Actor _

instance Show Actor where
  show = genericShow

-- | What a commit says it did.
newtype Message = Message String

derive instance Newtype Message _
derive newtype instance Eq Message
derive newtype instance Show Message

-- | A change's SHA-256, in hex.
newtype ChangeHash = ChangeHash String

derive instance Newtype ChangeHash _
derive newtype instance Eq ChangeHash
derive newtype instance Ord ChangeHash
derive newtype instance Show ChangeHash

-- | A version: the changes nothing else builds on yet. Concurrent edits make more than one.
newtype Heads = Heads (Array ChangeHash)

derive instance Newtype Heads _
derive newtype instance Eq Heads
derive newtype instance Show Heads

-- | A stable position in the text that moves along with edits around it. Keep it as its string.
newtype Cursor = Cursor String

derive instance Newtype Cursor _
derive newtype instance Eq Cursor
derive newtype instance Show Cursor

type Change =
  { hash :: ChangeHash
  , actor :: Actor
  -- | 1 for the actor's first change, 2 for its next, and so on.
  , sequence :: Int
  , message :: Maybe Message
  , time :: Instant
  , dependencies :: Heads
  }

-- | Deletes `delete` bytes at `at` and inserts `insert` there.
type Splice = { at :: ByteOffset, delete :: ByteLength, insert :: Text }

-- | A diff's edits apply in order: each `at` is an offset in the text as the edits before it
-- | left it.
data Edit
  = Inserted { at :: ByteOffset, text :: Text, by :: Actor }
  -- | Text the old version had, and who deleted it. Two actors can delete the same text
  -- | concurrently.
  | Deleted { at :: ByteOffset, text :: Text, by :: Array Actor }

derive instance Eq Edit
derive instance Generic Edit _

instance Show Edit where
  show = genericShow

data AutomergeError
  -- | The bytes aren't an Automerge document.
  = NotADocument String
  -- | The document has no text at its root key "text", so it wasn't made by `create`.
  | NoText
  -- | A version names a change the document doesn't have.
  | UnknownChange ChangeHash
  | OutOfRange ByteOffset
  -- | The offset falls inside a character's UTF-8 bytes.
  | NotACharacterBoundary ByteOffset
  | NamelessActor
  | InvalidCursor Cursor
  -- | The text holds half a UTF-16 surrogate pair, which UTF-8 can't store.
  | NotUtf8
  -- | Bytes that aren't a sync message.
  | UnreadableSyncMessage String
  | AutomergeFailed String

derive instance Eq AutomergeError
derive instance Generic AutomergeError _

instance Show AutomergeError where
  show = genericShow

-- | A new document whose first change, by `author`, writes `source`.
create :: ActorName -> Message -> Text -> Effect (Either AutomergeError Document)
create author message source = createImpl failure Right (un ActorName author) (un Message message) (un Text source)

load :: Bytes -> Effect (Either AutomergeError Document)
load bytes = loadImpl failure Right bytes

save :: Document -> Effect (Either AutomergeError Bytes)
save document = saveImpl failure Right document

text :: Document -> Effect (Either AutomergeError Text)
text document = textImpl failure (Right <<< Text) document

-- | Who makes the next changes. It commits edits not yet committed, without a message.
setActor :: ActorName -> Document -> Effect (Either AutomergeError Unit)
setActor author document = setActorImpl failure (Right unit) (un ActorName author) document

actor :: Document -> Effect (Either AutomergeError Actor)
actor document = actorImpl failure Right named' unnamed' document

-- | Edits the text. The edit is part of the next commit.
splice :: Splice -> Document -> Effect (Either AutomergeError Unit)
splice { at, delete, insert } document =
  spliceImpl failure (Right unit) (un ByteOffset at) (un ByteLength delete) (un Text insert) document

-- | Replaces the whole text with the fewest edits Automerge finds, so that concurrent edits
-- | elsewhere in the text survive a merge.
updateText :: Text -> Document -> Effect (Either AutomergeError Unit)
updateText source document = updateTextImpl failure (Right unit) (un Text source) document

-- | Makes the edits since the last commit a change, by the current actor. Nothing when there
-- | were none.
-- |
-- | Reading the history (`heads`, `changes`, `fork`, `diff`, …) or `setActor` commits waiting
-- | edits without a message, so commit before you look back.
-- | The text replaced as one change by the actor, with the message: actor, edit and commit in one
-- | step, so that nothing another goroutine does can come between them. `Nothing` when the text
-- | was already the same.
changeText :: ActorName -> Message -> Text -> Document -> Effect (Either AutomergeError (Maybe ChangeHash))
changeText (ActorName name) (Message message) (Text text) document = changeTextImpl failure (Right Nothing) (Right <<< Just <<< ChangeHash) name message text document

foreign import changeTextImpl :: forall r. (String -> String -> r) -> r -> (String -> r) -> String -> String -> String -> Document -> Effect r

commit :: Message -> Document -> Effect (Either AutomergeError (Maybe ChangeHash))
commit message document = commitImpl failure (Right Nothing) (Right <<< Just <<< ChangeHash) (un Message message) document

heads :: Document -> Effect (Either AutomergeError Heads)
heads document = headsImpl failure (Right <<< headsOf) document

-- | Every change, oldest first: each comes after the changes it depends on.
changes :: Document -> Effect (Either AutomergeError (Array Change))
changes document = changesImpl failure Right toChange named' unnamed' document
  where
  toChange hash author sequence message millis dependencies =
    { hash: ChangeHash hash
    , actor: author
    , sequence
    , message: if message == "" then Nothing else Just (Message message)
    , time: instant (Milliseconds millis) # fromMaybe bottom
    , dependencies: headsOf dependencies
    }

-- | The text as it was at a version.
textAt :: Heads -> Document -> Effect (Either AutomergeError Text)
textAt version document = textAtImpl failure (Right <<< Text) (hashes version) document

-- | An independent copy, with a new unnamed actor: name it before editing it.
fork :: Document -> Effect (Either AutomergeError Document)
fork document = forkImpl failure Right document

-- | An independent copy of the document as it was at a version, with a new unnamed actor.
forkAt :: Heads -> Document -> Effect (Either AutomergeError Document)
forkAt version document = forkAtImpl failure Right (hashes version) document

-- | Brings the changes of `other` that `document` lacks into `document`.
merge :: Document -> Document -> Effect (Either AutomergeError Unit)
merge other document = mergeImpl failure (Right unit) other document

-- | What happened to the text between two versions, and who did it.
diff :: Heads -> Heads -> Document -> Effect (Either AutomergeError (Array Edit))
diff before after document =
  diffImpl failure Right inserted deleted named' unnamed' (hashes before) (hashes after) document
  where
  inserted at insertedText by = Inserted { at: ByteOffset at, text: Text insertedText, by }
  deleted at deletedText by = Deleted { at: ByteOffset at, text: Text deletedText, by }

-- | A cursor before the character at the offset. At the end of the text it stays at the end.
cursor :: ByteOffset -> Document -> Effect (Either AutomergeError Cursor)
cursor at document = cursorImpl failure (Right <<< Cursor) (un ByteOffset at) document

-- | Where the cursor is now. If its character was deleted, where it was.
resolve :: Cursor -> Document -> Effect (Either AutomergeError ByteOffset)
resolve position document = resolveImpl failure (Right <<< ByteOffset) (un Cursor position) document

failure :: forall a. String -> String -> Either AutomergeError a
failure kind message = Left case kind of
  "load" -> NotADocument message
  "no-text" -> NoText
  "heads" -> UnknownChange (ChangeHash message)
  "range" -> offset OutOfRange
  "boundary" -> offset NotACharacterBoundary
  "actor" -> NamelessActor
  "cursor" -> InvalidCursor (Cursor message)
  "utf8" -> NotUtf8
  "sync" -> UnreadableSyncMessage message
  _ -> AutomergeFailed (kind <> ": " <> message)
  where
  offset problem = Int.fromString message # maybe (AutomergeFailed message) (problem <<< ByteOffset)

hashes :: Heads -> Array String
hashes version = un Heads version <#> un ChangeHash

headsOf :: Array String -> Heads
headsOf hexes = Heads (hexes <#> ChangeHash)

named' :: String -> Actor
named' name = Named (ActorName name)

unnamed' :: String -> Actor
unnamed' id = Unnamed (ActorId id)

foreign import createImpl :: forall r. (String -> String -> r) -> (Document -> r) -> String -> String -> String -> Effect r
foreign import loadImpl :: forall r. (String -> String -> r) -> (Document -> r) -> Bytes -> Effect r
foreign import saveImpl :: forall r. (String -> String -> r) -> (Bytes -> r) -> Document -> Effect r
foreign import textImpl :: forall r. (String -> String -> r) -> (String -> r) -> Document -> Effect r
foreign import textAtImpl :: forall r. (String -> String -> r) -> (String -> r) -> Array String -> Document -> Effect r
foreign import setActorImpl :: forall r. (String -> String -> r) -> r -> String -> Document -> Effect r
foreign import actorImpl :: forall r a. (String -> String -> r) -> (a -> r) -> (String -> a) -> (String -> a) -> Document -> Effect r
foreign import spliceImpl :: forall r. (String -> String -> r) -> r -> Int -> Int -> String -> Document -> Effect r
foreign import updateTextImpl :: forall r. (String -> String -> r) -> r -> String -> Document -> Effect r
foreign import commitImpl :: forall r. (String -> String -> r) -> r -> (String -> r) -> String -> Document -> Effect r
foreign import headsImpl :: forall r. (String -> String -> r) -> (Array String -> r) -> Document -> Effect r
foreign import changesImpl
  :: forall r change a
   . (String -> String -> r)
  -> (Array change -> r)
  -> (String -> a -> Int -> String -> Number -> Array String -> change)
  -> (String -> a)
  -> (String -> a)
  -> Document
  -> Effect r
foreign import forkImpl :: forall r. (String -> String -> r) -> (Document -> r) -> Document -> Effect r
foreign import forkAtImpl :: forall r. (String -> String -> r) -> (Document -> r) -> Array String -> Document -> Effect r
foreign import mergeImpl :: forall r. (String -> String -> r) -> r -> Document -> Document -> Effect r
foreign import diffImpl
  :: forall r edit a
   . (String -> String -> r)
  -> (Array edit -> r)
  -> (Int -> String -> a -> edit)
  -> (Int -> String -> Array a -> edit)
  -> (String -> a)
  -> (String -> a)
  -> Array String
  -> Array String
  -> Document
  -> Effect r
foreign import cursorImpl :: forall r. (String -> String -> r) -> (String -> r) -> Int -> Document -> Effect r
foreign import resolveImpl :: forall r. (String -> String -> r) -> (Int -> r) -> String -> Document -> Effect r

-- | What this side knows of another it syncs the document with, a page or another server: which
-- | changes it has and which are on their way. One per peer, for as long as the connection lasts;
-- | a peer that comes back gets a new one and the two sides find out again what is missing.
foreign import data Peer :: Type

newPeer :: Effect (Either AutomergeError Peer)
newPeer = newPeerImpl failure Right

foreign import newPeerImpl :: forall r. (String -> String -> r) -> (Peer -> r) -> Effect r

-- | One message of Automerge's sync protocol, as bytes.
newtype SyncMessage = SyncMessage Bytes

derive instance Newtype SyncMessage _

-- | What to send the peer next: the changes it lacks and what this side has. Nothing when the
-- | peer has everything, or hasn't answered the last message yet.
syncMessage :: Peer -> Document -> Effect (Either AutomergeError (Maybe SyncMessage))
syncMessage peer document = syncMessageImpl failure (Right Nothing) (Right <<< Just <<< SyncMessage) peer document

foreign import syncMessageImpl :: forall r. (String -> String -> r) -> r -> (Bytes -> r) -> Peer -> Document -> Effect r

-- | Takes in the peer's message: the changes it sent are in the document afterwards.
receiveSyncMessage :: Peer -> SyncMessage -> Document -> Effect (Either AutomergeError Unit)
receiveSyncMessage peer (SyncMessage bytes) document = receiveSyncMessageImpl failure (Right unit) peer bytes document

foreign import receiveSyncMessageImpl :: forall r. (String -> String -> r) -> r -> Peer -> Bytes -> Document -> Effect r
