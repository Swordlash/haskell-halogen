{-# LANGUAGE TypeFamilies #-}

-- | The backend: a mirror of the page the client shows, and the operations
-- that change it, recorded for the session to send.
--
-- Exposed for tests and tools that want to look at a recorder without a
-- session's sender in the way ("Halogen.Remote.Session" is how a program
-- uses it); what it exports may change between minor versions.
--
-- Every handle the driver holds ('Node', 'Element', 'Window', …) is a value
-- holding the number of a node of the mirror, made with 'toJSInt', which is
-- a number in a browser and an 'Int' natively: the mirror is looked up by
-- it in the recorder's table. A handle is never anything but a value of the
-- kind its backend makes, so code that hands one to the browser (an effect
-- given a 'Halogen.Query.HalogenM.getRef' element, in the loopback) gets an
-- error from the browser about a number, rather than the browser reading a
-- Haskell record as a JavaScript value.
--
-- Natively the value also answers for itself ('withNativeObject'): what the
-- program does to the page through the @Web.*@ types on a handle (a focus,
-- a dialog's @showModal@, the document's title) is recorded as an operation
-- for the client, if it is one the client performs ('operations'), and a
-- checked cast asks what the node is. In a browser the number answers
-- nothing.
--
-- __A node taken out and not put back by the end of the batch is gone, on
-- both sides.__ The browser forgets a node when nothing holds it, which a
-- client keeping a table of nodes cannot know unless it is told, so the
-- mirror and the client forget such a node themselves, with its subtree and
-- the listeners on them. Not when it is taken out, though: the driver keeps
-- a child component across its parent's render, and when the parent's
-- render replaces the element around the child's slot (a @div@ that becomes
-- a @section@), the old element is taken out with the child's node still in
-- it, and that same node is then put into the new element. So a removal
-- only detaches the node, which the recorder notes, and an insertion
-- attaches it again wherever it goes; when the batch is taken
-- ('takeBatch'), each noted node that still has no parent is forgotten with
-- what is under it then. The client applies the same rule to the batch it
-- receives (@jsbits/remote.js@).
--
-- That rule needs a batch never to end in the middle of a render, or the
-- node would be forgotten between its removal and its insertion. The
-- session wraps every render of its tree in 'whileRendering', a count of
-- the renders under way (they nest, a parent's around its children's), and
-- a batch is taken only while it is zero.
--
-- What the batch would say about a node that is gone by its end (the halt
-- of a removed element's children, which takes each out of it and stops
-- its listeners, a property set on it) is left out of it: the client
-- forgets the node with everything under it, so none of it would show.
-- That holds only for what the page is left with, though, and a method the
-- program called is carried out on the page as it is when the client gets
-- to it: a link clicked through its ref to start a download and hidden by
-- the same action, with the address that action gave it; a form submitted
-- with a field the action added and then took away. What a call does must
-- not depend on whether a batch was taken between it and the removal, so
-- nothing is left out of a batch before its last call, whichever node the
-- call is on: the client has the page then as the program had it. Only
-- what follows the last call is left out.
module Halogen.Remote.Internal
  ( -- * The monad
    RemoteDOM (..)
  , runRemoteDOM

    -- * The recorder
  , Recorder (..)
  , newRecorder
  , ready
  , takeBatch
  , whileRendering
  , close
  , bodyHandle
  , documentHandle
  , deliver
  , liveNodes
  , liveListeners

    -- * The page's address and stores
  , greet
  , moved
  , storageChanged
  , pageAddress

    -- * Ids
  , documentId
  , bodyId
  )
where

import Control.Concurrent.STM qualified as STM
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Fork (MonadFork (..), MonadKill (..))
import Control.Monad.Parallel (MonadParallel (..))
import Control.Monad.Primitive (PrimMonad (..), RealWorld)
import Control.Monad.UUID (MonadUUID (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foreign (foreignToBool, foreignToInt, foreignToString, readProp)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Scientific (floatingOrInteger)
import Data.Sequence qualified as Seq
import Data.Text qualified as Text
import Halogen.JSBits (JSVal, NativeObject (..), isNull, jsValText, textValue, toJSInt, withNativeObject)
import Halogen.Remote.Protocol (EventMessage (..), Hello (..), HistoryMove (..), ListenerId, NodeId, Op (..))
import Halogen.VDom.DOM.HandlerOptions (HandlerOptions)
import Halogen.VDom.DOM.Monad
  ( DomNodeKind (..)
  , MirroredProps (..)
  , MonadAttributes (..)
  , MonadBrowserDOM (..)
  , MonadDOM (..)
  , PropScalar (..)
  , StorageKind (..)
  , countMirrored
  , modifyProps
  , noProps
  , propScalar
  , setMirroredValue
  )
import Halogen.VDom.Types (ElemName (..), Namespace (..), elementInstanceOf)
import Protolude hiding (Handler, handle, join)
import UnliftIO (MonadUnliftIO (..))
import UnliftIO.Async qualified as Async
import UnliftIO.Exception qualified as Exception
import UnliftIO.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Web.DOM.Internal.Types (Document (..), Element (..), HTMLDocument (..), HTMLElement (..), Node (..), Window (..))
import Web.DOM.ParentNode (QuerySelector (..))
import Web.Event.Event (EventType (..))
import Web.Event.Internal.Types (Event, EventTarget (..))
import Web.HTML.Common (AttrName (..), PropName (..))
import Web.HTML.HTMLDocument.ReadyState (ReadyState (Complete))

-- | The monad a component sent over a wire runs in: everything the driver
-- asks of a component monad, over 'IO', with the session's recorder to
-- hand. A component should not name it (only an entry point does, as only
-- an entry point names 'Halogen.VDom.DOM.Monad.BrowserDOM'), so that the
-- same component can be mounted in a page or sent over a wire.
newtype RemoteDOM a = RemoteDOM (ReaderT Recorder IO a)
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadUnliftIO
    , MonadThrow
    , MonadCatch
    , MonadMask
    )

runRemoteDOM :: Recorder -> RemoteDOM a -> IO a
runRemoteDOM recorder (RemoteDOM program) = runReaderT program recorder

recorderHere :: RemoteDOM Recorder
recorderHere = RemoteDOM ask

instance PrimMonad RemoteDOM where
  type PrimState RemoteDOM = RealWorld
  primitive = RemoteDOM . primitive

instance MonadFork RemoteDOM where
  type Fork RemoteDOM = Async.Async
  fork program = withRunInIO $ \run -> Async.async (run program)
  join = liftIO . Async.wait

instance MonadKill RemoteDOM where
  kill e forked = liftIO (Async.cancelWith forked e)

instance MonadParallel RemoteDOM where
  type Parallel RemoteDOM = Async.Concurrently RemoteDOM
  parallel = Async.Concurrently
  sequential = Async.runConcurrently

instance MonadUUID RemoteDOM where
  generateV4 = liftIO generateV4

--------------------------------------------------------------------------------
-- The mirror
--------------------------------------------------------------------------------

data Kind
  = ElementNode (Maybe Namespace) ElemName
  | TextNode
  | DocumentNode

-- | One node of the page, as far as the program can know it: what it has
-- been told to be, and the values of its form controls as the last event
-- from the page reported them.
data RemoteNode = RemoteNode
  { ident :: NodeId
  , handle :: JSVal
  -- ^ The value every handle for this node holds, made once: the node's
  -- number, answering for itself ('operations').
  , kind :: Kind
  , content :: IORef Text
  , kids :: IORef [RemoteNode]
  , parent :: IORef (Maybe RemoteNode)
  , attrs :: IORef (Map (Maybe Text, Text) Text)
  , props :: IORef MirroredProps
  -- ^ The node's properties, with its count of held actions, in one
  -- reference ('MirroredProps').
  , listening :: IORef [(Text, ListenerId)]
  , valueSent :: IORef Bool
  -- ^ Whether the program has sent the element a @value@ since it last
  -- removed it. Until it has, the mirror's @value@ is only what the page
  -- last reported, which may be behind what the page shows.
  }

instance Eq RemoteNode where
  a == b = a.ident == b.ident

-- | A listener, before and after it listens: what it runs, under a number.
data RemoteListener = RemoteListener
  { ident :: ListenerId
  , fire :: Event -> RemoteDOM ()
  }

-- | A listener the page is listening for, and on how many nodes.
data Attached = Attached
  { fire :: Event -> RemoteDOM ()
  , count :: Int
  }

-- | One session's side of the wire: the mirror, the listeners, and the
-- operations not yet sent.
data Recorder = Recorder
  { nodes :: IORef (IntMap RemoteNode)
  , nextNode :: IORef NodeId
  , nextListener :: IORef ListenerId
  , listeners :: IORef (IntMap Attached)
  , pending :: STM.TVar (Seq Op)
  , taken :: STM.TVar Int
  -- ^ How many batches have been taken: the operations pending now go out
  -- in the next.
  , detached :: STM.TVar (IntMap RemoteNode)
  -- ^ The nodes taken out of their parents since the last batch was taken:
  -- those still without one when the next is are forgotten.
  , rendering :: STM.TVar Int
  -- ^ How many renders are under way: a batch is taken only between them.
  , open :: STM.TVar Bool
  -- ^ Recording; 'False' once the session is over, when an operation has
  -- no one to go to.
  , storage :: IORef (Map StorageKind (Map Text Text))
  , sink :: Sink
  , document :: RemoteNode
  , body :: RemoteNode
  }

documentId, bodyId :: NodeId
documentId = 0
bodyId = 1

-- | A recorder with a document holding a body, which the client has as the
-- window and the container it attached to, and nothing pending.
newRecorder :: IO Recorder
newRecorder = do
  sink <-
    Sink
      <$> newIORef IntMap.empty
      <*> STM.newTVarIO Seq.empty
      <*> STM.newTVarIO True
      <*> (Address <$> newIORef "" <*> newIORef "/" <*> newIORef Nothing)
  root <- blank sink documentId DocumentNode
  body <- blank sink bodyId (ElementNode Nothing (ElemName "body"))
  writeIORef root.kids [body]
  writeIORef body.parent (Just root)
  writeIORef sink.nodes (IntMap.fromList [(documentId, root), (bodyId, body)])
  Recorder sink.nodes
    <$> newIORef (bodyId + 1)
    <*> newIORef 1
    <*> newIORef IntMap.empty
    <*> pure sink.pending
    <*> STM.newTVarIO 0
    <*> STM.newTVarIO IntMap.empty
    <*> STM.newTVarIO 0
    <*> pure sink.open
    <*> newIORef Map.empty
    <*> pure sink
    <*> pure root
    <*> pure body

-- | What a node's handle needs to record what the program does to the page
-- through it: the recorder's table and its pending operations, which a
-- handle reaches from 'IO', on whatever thread the component's effect runs.
data Sink = Sink
  { nodes :: IORef (IntMap RemoteNode)
  , pending :: STM.TVar (Seq Op)
  , open :: STM.TVar Bool
  , address :: Address
  }

-- | Where the page is, as it last said and as the program has moved it
-- since: what the window's @location@ answers, and its @document@'s
-- @baseURI@.
data Address = Address
  { origin :: IORef Text
  -- ^ The scheme, host and port, empty until the page says.
  , local :: IORef Text
  -- ^ @pathname + search + hash@, @\"\/\"@ until the page says.
  , base :: IORef (Maybe Text)
  -- ^ The address of the page's @\<base href>@, if it has one.
  }

blank :: Sink -> NodeId -> Kind -> IO RemoteNode
blank sink ident kind =
  RemoteNode ident handle kind
    <$> newIORef ""
    <*> newIORef []
    <*> newIORef Nothing
    <*> newIORef Map.empty
    <*> newIORef noProps
    <*> newIORef []
    <*> newIORef False
  where
    handle = withNativeObject (operations sink ident kind handle) (toJSInt ident)

-- | What a node's handle does when the program uses the @Web.*@ types on
-- it ("Halogen.JSBits.Fields"): a call or an assignment the client may
-- carry out is recorded for it, after what is recorded already (so after
-- the operations that made the node), and joins the batch being recorded:
-- a render's, if a render is under way (a focus in an @Initialize@ is in
-- the batch with the element's creation), or the next. Anything else, and
-- anything on a node the program has forgotten, does nothing, as before.
--
-- A checked cast asks what the node is ('elementInstanceOf'), so
-- 'Halogen.Query.getHTMLElementRef' and a dialog's @fromElement@ find it;
-- the document is the window too, as node 0 is both, and is its own
-- @document@, and has the page's @location@ and @history@
-- ('locationObject', 'historyObject'). Reads, and methods with a result
-- (@getAttribute@, @closest@, @contains@), are not answered, but for
-- what the session mirrors of the page (its address, and the document's
-- @baseURI@ when the page has a @\<base href>@): the page has the values,
-- across the wire, and a read cannot wait for them.
operations :: Sink -> NodeId -> Kind -> JSVal -> NativeObject JSVal
operations sink ident kind self =
  NativeObject
    { call = \method arguments -> case kind of
        ElementNode {} -> for_ (allowedCall method arguments) (recordFrom sink ident . Call ident method)
        _ -> pass
    , invoke = \_ _ -> pure Nothing
    , set = \name value -> case kind of
        DocumentNode | name == "title" -> recordFrom sink ident (Assign ident name (Aeson.String (foreignToString value)))
        _ -> pass
    , get = \name -> case kind of
        DocumentNode
          | name == "document" -> Just self
          | name == "location" -> Just (withNativeObject (locationObject sink.address) (toJSInt ident))
          | name == "history" -> Just (withNativeObject (historyObject sink) (toJSInt ident))
        _ -> Nothing
    , live = \name -> case kind of
        DocumentNode | name == "baseURI" -> fmap textValue <$> readIORef sink.address.base
        _ -> pure Nothing
    , instanceOf = \klass -> case kind of
        ElementNode ns name -> elementInstanceOf ns name klass
        TextNode -> klass `elem` ["EventTarget", "Node", "CharacterData", "Text"]
        DocumentNode -> klass `elem` ["EventTarget", "Node", "Document", "HTMLDocument", "Window"]
    }

-- | The window's @location@: the mirror of the page's address, read. An
-- assignment (a load of another page) does nothing.
locationObject :: Address -> NativeObject JSVal
locationObject address =
  NativeObject
    { call = \_ _ -> pass
    , invoke = \_ _ -> pure Nothing
    , set = \_ _ -> pass
    , get = const Nothing
    , live = \name -> do
        origin <- readIORef address.origin
        here <- readIORef address.local
        let (path, search, fragment) = parts here
        pure . fmap textValue $ case name of
          "href" -> Just (origin <> here)
          "origin" -> Just origin
          "pathname" -> Just path
          "search" -> Just search
          "hash" -> Just fragment
          _ -> Nothing
    , instanceOf = (== "Location")
    }

-- | The window's @history@: a push or a replacement moves the mirror of the
-- page's address at once and is recorded for the page, as is a move through
-- the entries, which the page reports back when it has gone there
-- ('moved'). The state a push is given is not sent: the page's entries get
-- @null@, as the router gives them.
historyObject :: Sink -> NativeObject JSVal
historyObject sink =
  NativeObject
    { call = \method arguments -> case (method, arguments) of
        ("pushState", [_, _, target]) -> write Push target
        ("replaceState", [_, _, target]) -> write Replace target
        ("back", []) -> recordAny sink (HistoryOp (Go (-1)))
        ("forward", []) -> recordAny sink (HistoryOp (Go 1))
        ("go", [n]) -> recordAny sink (HistoryOp (Go (foreignToInt n)))
        _ -> pass
    , invoke = \_ _ -> pure Nothing
    , set = \_ _ -> pass
    , get = const Nothing
    , live = \_ -> pure Nothing
    , instanceOf = (== "History")
    }
  where
    write how given = do
      let target = if isNull given then Nothing else Just (jsValText given)
      for_ target $ \t -> do
        base <- readIORef sink.address.base
        origin <- readIORef sink.address.origin
        here <- readIORef sink.address.local
        let (origin', here') = resolve base origin here t
        writeIORef sink.address.origin origin'
        writeIORef sink.address.local here'
      recordAny sink (HistoryOp (how target))

-- | An address's @pathname@, @search@ and @hash@.
parts :: Text -> (Text, Text, Text)
parts here = (path, search, fragment)
  where
    (beforeHash, fragment) = Text.breakOn "#" here
    (path, search) = Text.breakOn "?" beforeHash

-- | A whole address as its origin and the rest; an address with no scheme
-- has no origin.
splitHref :: Text -> (Text, Text)
splitHref href = case Text.breakOn "://" href of
  (_, "") -> ("", orRoot href)
  (scheme, rest) ->
    let (host, here) = Text.break (`elem` ['/', '?', '#']) (Text.drop 3 rest)
     in (scheme <> "://" <> host, orRoot here)
  where
    orRoot t = if "/" `Text.isPrefixOf` t then t else "/" <> t

-- | Where an address a program pushes takes the page, from where it is: as
-- the browser resolves it against the page's base (its @\<base href>@ or
-- its own address), short of normalising dot segments. The router writes
-- paths from the root, and fragments after them.
resolve :: Maybe Text -> Text -> Text -> Text -> (Text, Text)
resolve base origin here target
  | absolute = splitHref target
  | "//" `Text.isPrefixOf` target = splitHref (Text.takeWhile (/= ':') origin <> ":" <> target)
  | "/" `Text.isPrefixOf` target = (origin, target)
  | "?" `Text.isPrefixOf` target = (origin, basePath <> target)
  | "#" `Text.isPrefixOf` target = (origin, basePath <> baseQuery <> target)
  | Text.null target = (origin, basePath <> baseQuery)
  | otherwise = (origin, Text.dropWhileEnd (/= '/') basePath <> target)
  where
    (basePath, baseQuery, _) = parts (maybe here (snd . splitHref) base)
    -- A scheme: what comes before the first colon, letters and digits and
    -- @+-.@, before any slash.
    absolute = case Text.breakOn ":" target of
      (scheme, rest) -> not (Text.null rest) && not (Text.null scheme) && Text.all (\c -> isAlphaNum c || c `elem` ['+', '-', '.']) scheme

-- | Record an operation about the page, not about a node, unless the
-- recorder is closed.
recordAny :: Sink -> Op -> IO ()
recordAny sink op = STM.atomically $ do
  open <- STM.readTVar sink.open
  when open $ STM.modifyTVar' sink.pending (Seq.|> op)

-- | What the page said first: its address, its base and this library's
-- items of its stores, which the mirror takes in place of what it had.
greet :: Recorder -> Hello -> IO ()
greet recorder hello = do
  moved recorder hello.location
  writeIORef recorder.sink.address.base hello.base
  writeIORef recorder.storage (Map.fromList [(LocalStorage, hello.local), (SessionStorage, hello.session)])

-- | The page's whole address, now that it has moved through its history.
moved :: Recorder -> Text -> IO ()
moved recorder href = do
  let (origin, here) = splitHref href
  writeIORef recorder.sink.address.origin origin
  writeIORef recorder.sink.address.local here

-- | Another tab's change to a store: an item written or removed, or the
-- store emptied (no key).
storageChanged :: Recorder -> StorageKind -> Maybe Text -> Maybe Text -> IO ()
storageChanged recorder kind key value = atomicModifyIORef' recorder.storage $ \m -> (,()) $ case key of
  Nothing -> Map.insert kind Map.empty m
  Just k -> Map.alter (Just . maybe identity (Map.insert k) value . Map.delete k . fromMaybe Map.empty) kind m

-- | Where the mirror has the page: its whole address.
pageAddress :: Recorder -> IO Text
pageAddress recorder = (<>) <$> readIORef recorder.sink.address.origin <*> readIORef recorder.sink.address.local

-- | The methods the client performs, each with the arguments it takes,
-- read from what the program passed: the arguments to send, or 'Nothing'
-- for a call that is not one of them. The client has the same list; see
-- "Halogen.Remote.Protocol".
allowedCall :: Text -> [JSVal] -> Maybe [Aeson.Value]
allowedCall method arguments = case method of
  "focus" -> Just (options [("preventScroll", fmap Aeson.Bool . readProp "preventScroll" (Just . foreignToBool))])
  "scrollIntoView" -> Just (options [(k, fmap Aeson.String . readProp k (Just . foreignToString)) | k <- ["block", "inline", "behavior"]])
  "close" -> Just [Aeson.String (foreignToString a) | a <- take 1 arguments]
  _
    | method `elem` ["blur", "click", "select", "show", "showModal"] -> Just []
    | otherwise -> Nothing
  where
    -- The options object of the first argument, with the fields read; none
    -- when it has none of them.
    options fields = case arguments of
      a : _
        | found@(_ : _) <- [(Key.fromText k, v) | (k, read') <- fields, Just v <- [read' a]] ->
            [Aeson.Object (KeyMap.fromList found)]
      _ -> []

-- | Record an operation about a node from a handle, unless the node has
-- been forgotten or the recorder closed.
recordFrom :: Sink -> NodeId -> Op -> IO ()
recordFrom sink ident op = do
  known <- IntMap.member ident <$> readIORef sink.nodes
  when known $ STM.atomically $ do
    open <- STM.readTVar sink.open
    when open $ STM.modifyTVar' sink.pending (Seq.|> op)

-- | The body, as the driver mounts into it.
bodyHandle :: Recorder -> HTMLElement
bodyHandle recorder = HTMLElement recorder.body.handle

-- | The document, which the driver renders with.
documentHandle :: Recorder -> Document
documentHandle recorder = Document recorder.document.handle

-- | Wait until there is something to send and no render is under way:
-- 'False' at once when the recorder is closed.
ready :: Recorder -> STM.STM Bool
ready recorder = do
  open <- STM.readTVar recorder.open
  if not open
    then pure False
    else do
      ops <- STM.readTVar recorder.pending
      depth <- STM.readTVar recorder.rendering
      STM.check (not (Seq.null ops) && depth == 0)
      pure True

-- | Take what is pending as a batch, once no render is under way (waiting
-- for the one there is to end), and forget the nodes it leaves without a
-- parent: 'Nothing' once the recorder is closed. What the batch says about
-- the nodes forgotten, other than their removal and the insertions that
-- moved nodes about, is left out, after the batch's last call of a method
-- (see the module's header).
takeBatch :: Recorder -> IO (Maybe [Op])
takeBatch recorder = do
  taken <- STM.atomically $ do
    open <- STM.readTVar recorder.open
    if not open
      then pure Nothing
      else do
        STM.readTVar recorder.rendering >>= STM.check . (== 0)
        ops <- STM.swapTVar recorder.pending Seq.empty
        STM.modifyTVar' recorder.taken (+ 1)
        out <- STM.swapTVar recorder.detached IntMap.empty
        pure (Just (ops, out))
  for taken $ \(ops, out) -> do
    gone <- fmap IntSet.unions . for (IntMap.elems out) $ \node ->
      readIORef node.parent >>= \case
        Nothing -> forget recorder node
        Just _ -> pure IntSet.empty
    pure (leavingOut gone (toList ops))
  where
    -- What is said about a forgotten node is left out only after the last
    -- method the batch calls: up to there the client must have the page
    -- as the program had it when it called, the nodes that go included.
    leavingOut gone ops =
      let called = \case
            Call {} -> True
            _ -> False
          (after, upToCall) = break called (reverse ops)
       in reverse upToCall <> filter (not . within gone) (reverse after)
    -- An operation whose effect stays inside what is forgotten. A removal
    -- from a forgotten node is one only when the child is forgotten too: a
    -- child that lives on is put somewhere else by an insertion the batch
    -- keeps, and the client takes it from where it was then.
    within gone = \case
      SetText n _ -> n `IntSet.member` gone
      Remove p c -> p `IntSet.member` gone && c `IntSet.member` gone
      SetAttribute n _ _ _ -> n `IntSet.member` gone
      RemoveAttribute n _ _ -> n `IntSet.member` gone
      SetProperty n _ _ -> n `IntSet.member` gone
      RemoveProperty n _ -> n `IntSet.member` gone
      Listen n _ _ -> n `IntSet.member` gone
      Unlisten n _ _ -> n `IntSet.member` gone
      ListenerOptions n _ _ _ -> n `IntSet.member` gone
      Assign n _ _ -> n `IntSet.member` gone
      -- A 'Call' on a forgotten node cannot follow the last call.
      _ -> False

-- | Run a render, counted as under way while it runs (and fails), so that no
-- batch is taken in the middle of it.
whileRendering :: RemoteDOM a -> RemoteDOM a
whileRendering program = do
  recorder <- recorderHere
  let by n = liftIO (STM.atomically (STM.modifyTVar' recorder.rendering (+ n)))
  Exception.bracket_ (by 1) (by (-1)) program

-- | Stop recording, and forget the mirror and the listeners.
close :: Recorder -> IO ()
close recorder = do
  STM.atomically $ do
    STM.writeTVar recorder.open False
    STM.writeTVar recorder.pending Seq.empty
    STM.writeTVar recorder.detached IntMap.empty
  writeIORef recorder.listeners IntMap.empty
  writeIORef recorder.nodes (IntMap.fromList [(documentId, recorder.document), (bodyId, recorder.body)])

liveNodes :: Recorder -> IO Int
liveNodes recorder = IntMap.size <$> readIORef recorder.nodes

liveListeners :: Recorder -> IO Int
liveListeners recorder = IntMap.size <$> readIORef recorder.listeners

record :: Op -> RemoteDOM ()
record op = do
  recorder <- recorderHere
  liftIO $ STM.atomically $ do
    open <- STM.readTVar recorder.open
    when open $ STM.modifyTVar' recorder.pending (Seq.|> op)

newNode :: Kind -> RemoteDOM RemoteNode
newNode kind = do
  recorder <- recorderHere
  liftIO $ do
    ident <- atomicModifyIORef' recorder.nextNode (\n -> (n + 1, n))
    node <- blank recorder.sink ident kind
    atomicModifyIORef' recorder.nodes (\m -> (IntMap.insert ident node m, ()))
    pure node

-- | The node a handle holds, if it is still there.
nodeOf :: JSVal -> RemoteDOM (Maybe RemoteNode)
nodeOf value = do
  recorder <- recorderHere
  IntMap.lookup (foreignToInt value) <$> readIORef recorder.nodes

-- | Act on the node a handle holds; on a forgotten one, do nothing.
withNode :: JSVal -> (RemoteNode -> RemoteDOM ()) -> RemoteDOM ()
withNode value act = nodeOf value >>= traverse_ act

-- | Take a node out of its parent, in the mirror only: the client's
-- insertion does the same by itself.
detach :: RemoteNode -> IO ()
detach node =
  readIORef node.parent >>= \case
    Nothing -> pass
    Just parent -> do
      modifyIORef' parent.kids (filter (/= node))
      writeIORef node.parent Nothing

-- | Put a child before a reference node of a parent (at the end for
-- 'Nothing', or when the reference is not the parent's), and say so.
insertAt :: RemoteNode -> Maybe RemoteNode -> RemoteNode -> RemoteDOM ()
insertAt child reference parent
  | child == parent = pass
  | otherwise = do
      index <- liftIO $ do
        detach child
        siblings <- readIORef parent.kids
        let (before, after) = case reference of
              Just ref | ref `elem` siblings -> break (== ref) siblings
              _ -> (siblings, [])
        writeIORef parent.kids (before <> [child] <> after)
        writeIORef child.parent (Just parent)
        pure (length before)
      record (Insert parent.ident index child.ident)

-- | Take a child out of its parent, say so, and note it: unless something
-- puts it back before the batch is taken, it is forgotten then.
removeFrom :: RemoteNode -> RemoteNode -> RemoteDOM ()
removeFrom child parent = do
  current <- readIORef child.parent
  when (current == Just parent) $ do
    recorder <- recorderHere
    liftIO $ do
      detach child
      STM.atomically (STM.modifyTVar' recorder.detached (IntMap.insert child.ident child))
    record (Remove parent.ident child.ident)

-- | Forget a node and its subtree, and let go of their listeners: the
-- numbers of the nodes forgotten. A node forgotten already is not again.
forget :: Recorder -> RemoteNode -> IO IntSet.IntSet
forget recorder node = do
  known <- atomicModifyIORef' recorder.nodes (\m -> (IntMap.delete node.ident m, IntMap.member node.ident m))
  if not known
    then pure IntSet.empty
    else do
      attached <- readIORef node.listening
      for_ attached $ \(_, listener) -> atomicModifyIORef' recorder.listeners (\m -> (IntMap.update release listener m, ()))
      below <- traverse (forget recorder) =<< readIORef node.kids
      pure (IntSet.insert node.ident (IntSet.unions below))
  where
    release a = if a.count <= 1 then Nothing else Just a {count = a.count - 1}

siblingOf :: ([RemoteNode] -> [RemoteNode] -> Maybe RemoteNode) -> RemoteNode -> IO (Maybe RemoteNode)
siblingOf pick node =
  readIORef node.parent >>= \case
    Nothing -> pure Nothing
    Just parent -> do
      siblings <- readIORef parent.kids
      let (before, after) = break (== node) siblings
      pure (pick before (drop 1 after))

asNode :: RemoteNode -> Node
asNode node = Node node.handle

nodeValue :: Node -> JSVal
nodeValue (Node value) = value

elementValue :: Element -> JSVal
elementValue (Element value) = value

--------------------------------------------------------------------------------
-- The instances
--------------------------------------------------------------------------------

instance MonadDOM RemoteDOM where
  type DomNode RemoteDOM = Node
  type DomElement RemoteDOM = Element
  type DomDocument RemoteDOM = Document
  type DomEventListener RemoteDOM = RemoteListener
  type DomEventTarget RemoteDOM = EventTarget

  mkEventListener fire = do
    recorder <- recorderHere
    ident <- liftIO $ atomicModifyIORef' recorder.nextListener (\n -> (n + 1, n))
    pure RemoteListener {ident, fire}

  elementToNode (Element value) = pure (Node value)
  elementToEventTarget (Element value) = pure (EventTarget value)
  sameNode a b = pure (foreignToInt (nodeValue a) == foreignToInt (nodeValue b))

  createTextNode text _ = do
    node <- newNode TextNode
    writeIORef node.content text
    record (CreateText node.ident text)
    pure (asNode node)

  -- As in the DOM: an element's text content replaces its children with one
  -- text node (none for empty text), sent as the removals and the insertion
  -- that are, so that the client and the mirror agree on the new node's
  -- number.
  setTextContent text value = withNode (nodeValue value) $ \node -> case node.kind of
    TextNode -> do
      writeIORef node.content text
      record (SetText node.ident text)
    DocumentNode -> pass
    ElementNode {} -> do
      children <- readIORef node.kids
      for_ children (`removeFrom` node)
      unless (Text.null text) $ do
        child <- newNode TextNode
        writeIORef child.content text
        record (CreateText child.ident text)
        insertAt child Nothing node

  createElement namespace name@(ElemName tag) _ = do
    node <- newNode (ElementNode namespace name)
    record (Create node.ident ((\(Namespace ns) -> ns) <$> namespace) tag)
    pure (Element node.handle)

  -- The browser backends' guard: an insertion that would not move the child
  -- does nothing.
  insertChildIx index child parent =
    withNode (nodeValue child) $ \c -> withNode (nodeValue parent) $ \p -> do
      occupant <- (`atMay` index) <$> readIORef p.kids
      when (occupant /= Just c) $ insertAt c occupant p

  removeChild child parent =
    withNode (nodeValue child) $ \c -> withNode (nodeValue parent) $ \p -> removeFrom c p

  parentNode value = nodeOf (nodeValue value) >>= maybe (pure Nothing) (fmap (fmap asNode) . readIORef . (.parent))
  nextSibling value = nodeOf (nodeValue value) >>= maybe (pure Nothing) (fmap (fmap asNode) . liftIO . siblingOf (\_ after -> head after))
  firstChild value = nodeOf (nodeValue value) >>= maybe (pure Nothing) (fmap (fmap asNode . head) . readIORef . (.kids))
  nodeKind value =
    nodeOf (nodeValue value) >>= \case
      Nothing -> pure OtherKind
      Just node -> case node.kind of
        ElementNode ns name -> pure (ElementKind ns name)
        TextNode -> TextKind <$> readIORef node.content
        DocumentNode -> pure OtherKind
  nodeToElement value =
    nodeOf (nodeValue value) <&> \case
      Just RemoteNode {kind = ElementNode {}, handle} -> Just (Element handle)
      _ -> Nothing

  addEventListener (EventType ty) listener (EventTarget target) = withNode target $ \node -> do
    recorder <- recorderHere
    liftIO $ do
      modifyIORef' node.listening ((ty, listener.ident) :)
      let attached = Attached {fire = listener.fire, count = 1}
          more _ old = old {count = old.count + 1}
      atomicModifyIORef' recorder.listeners (\m -> (IntMap.insertWith more listener.ident attached m, ()))
    record (Listen node.ident ty listener.ident)

  removeEventListener (EventType ty) listener (EventTarget target) = withNode target $ \node -> do
    recorder <- recorderHere
    present <- elem (ty, listener.ident) <$> readIORef node.listening
    when present $ do
      liftIO $ do
        modifyIORef' node.listening (deleteOnce (ty, listener.ident))
        let release a = if a.count <= 1 then Nothing else Just a {count = a.count - 1}
        atomicModifyIORef' recorder.listeners (\m -> (IntMap.update release listener.ident m, ()))
      record (Unlisten node.ident ty listener.ident)
    where
      deleteOnce x = \case
        [] -> []
        y : ys
          | x == y -> ys
          | otherwise -> y : deleteOnce x ys

  setListenerOptions = setOptions

-- What a listener's handler declared goes to the client, which acts on it
-- while the page dispatches the event (see "Halogen.Remote.Protocol"), for
-- a listener the node has.
setOptions :: EventType -> HandlerOptions -> RemoteListener -> EventTarget -> RemoteDOM ()
setOptions (EventType ty) options listener (EventTarget target) = withNode target $ \node -> do
  present <- elem (ty, listener.ident) <$> readIORef node.listening
  when present $ record (ListenerOptions node.ident ty listener.ident options)

instance MonadAttributes RemoteDOM where
  setAttribute namespace (AttrName name) value el = withNode (elementValue el) $ \node -> do
    let ns = (\(Namespace n) -> n) <$> namespace
    modifyIORef' node.attrs (Map.insert (ns, name) value)
    record (SetAttribute node.ident ns name value)

  removeAttribute namespace (AttrName name) el = withNode (elementValue el) $ \node -> do
    let ns = (\(Namespace n) -> n) <$> namespace
    present <- Map.member (ns, name) <$> readIORef node.attrs
    when present $ do
      modifyIORef' node.attrs (Map.delete (ns, name))
      record (RemoveAttribute node.ident ns name)

  hasAttribute namespace (AttrName name) el =
    nodeOf (elementValue el) >>= \case
      Nothing -> pure False
      Just node -> Map.member ((\(Namespace n) -> n) <$> namespace, name) <$> readIORef node.attrs

  setProperty (PropName name) value el = withNode (elementValue el) $ \node -> do
    let scalar = propScalar value
    liftIO $ modifyProps node.props (Map.insert name scalar)
    record (SetProperty node.ident name scalar)

  propertyEquals (PropName name) value el =
    nodeOf (elementValue el) >>= \case
      Nothing -> pure False
      Just node -> (== Just (propScalar value)) . Map.lookup name . (.values) <$> readIORef node.props

  removeProperty (PropName name) el = withNode (elementValue el) $ \node -> do
    liftIO $ modifyProps node.props (Map.delete name)
    when (name == "value") $ writeIORef node.valueSent False
    record (RemoveProperty node.ident name)

  countHeldActions n el = withNode (elementValue el) $ \node ->
    liftIO $ countMirrored node.props n

  -- The mirror takes a reader's edit from the event that reports it, on
  -- the thread that then runs the listener ('deliver'), so the mirror's
  -- step is the in-memory one. A write it makes goes to the client.
  --
  -- The mirror learns a field's @value@ only from events, so a field the
  -- program did not control may show text the mirror has not seen (typed
  -- with no @input@ listener). The first @value@ sent after control is
  -- taken goes to the client even when the mirror already holds it; the
  -- client then compares it with the field itself. Later ones are sent
  -- only when the mirror differs, except the empty text, which is always
  -- sent: the renderer lets go of a form field's @value@ by writing the
  -- empty text through this step (so that a hold covers it), and after
  -- that the field is the reader's again, whatever the mirror reads. An
  -- empty text sent to a field that holds it changes nothing there.
  setValueUnlessHeld value el =
    nodeOf (elementValue el) >>= \case
      Nothing -> pure True
      Just node -> do
        let scalar = propScalar value
        liftIO (setMirroredValue node.props scalar) >>= \case
          Nothing -> pure False
          Just written -> do
            sent <- atomicModifyIORef' node.valueSent (True,)
            when (written || not sent || scalar == ScalarText "") $ record (SetProperty node.ident "value" scalar)
            pure True

-- | The session's document stands for the window too, as the in-memory
-- DOM's does: a listener on the window is a listener on node 0, which the
-- client has as its window. Its @location@ and @history@ are the page's
-- (see 'locationObject' and 'historyObject'), and its stores the page's.
instance MonadBrowserDOM RemoteDOM where
  insertBefore inserted sibling parent =
    withNode (nodeValue inserted) $ \child -> withNode (nodeValue sibling) $ \ref -> withNode (nodeValue parent) $ \p -> do
      already <- liftIO (siblingOf (\before _ -> lastMay before) ref)
      when (already /= Just child) $ insertAt child (Just ref) p

  appendChild inserted parent =
    withNode (nodeValue inserted) $ \child -> withNode (nodeValue parent) $ \p -> do
      end <- lastMay <$> readIORef p.kids
      when (end /= Just child) $ insertAt child Nothing p

  replaceChild inserted old parent =
    withNode (nodeValue inserted) $ \new -> withNode (nodeValue old) $ \o -> withNode (nodeValue parent) $ \p ->
      when (new /= o) $ do
        insertAt new (Just o) p
        removeFrom o p

  window = Window . (.document.handle) <$> recorderHere
  windowToEventTarget (Window value) = pure (EventTarget value)
  document (Window value) = pure (HTMLDocument value)
  documentToNode (HTMLDocument value) = pure (Node value)

  querySelector (QuerySelector selector) value =
    nodeOf (nodeValue value) >>= \case
      Nothing -> pure Nothing
      Just root -> liftIO $ fmap (\n -> Element n.handle) <$> query selector root

  readyState _ = pure Complete

  -- The page's stores, as the mirror has them: what the page said it held
  -- of this library's when it connected, what other tabs changed since,
  -- and what the program wrote, which is sent for the page to write too.
  -- A write the page refuses (its quota, its storage denied) is logged
  -- there, and the program cannot know.
  readStorageItem kind key = do
    recorder <- recorderHere
    Map.lookup key . Map.findWithDefault Map.empty kind <$> readIORef recorder.storage
  writeStorageItem kind key text = do
    recorder <- recorderHere
    atomicModifyIORef' recorder.storage (\m -> (Map.insertWith Map.union kind (Map.singleton key text) m, ()))
    record (StorageOp kind key (Just text))
  removeStorageItem kind key = do
    recorder <- recorderHere
    atomicModifyIORef' recorder.storage (\m -> (Map.adjust (Map.delete key) kind m, ()))
    record (StorageOp kind key Nothing)
  storageItemKeys kind = do
    recorder <- recorderHere
    Map.keys . Map.findWithDefault Map.empty kind <$> readIORef recorder.storage

-- | Depth first, the first element below the root a selector matches: a tag
-- name, @#id@ or @.class@, the selectors the library itself uses, as the
-- in-memory DOM has them. Anything else finds nothing.
query :: Text -> RemoteNode -> IO (Maybe RemoteNode)
query selector = below
  where
    below node = readIORef node.kids >>= firstOf
    firstOf = \case
      [] -> pure Nothing
      c : cs -> do
        hit <- matches c
        if hit then pure (Just c) else below c >>= maybe (firstOf cs) (pure . Just)
    matches node = case node.kind of
      ElementNode _ (ElemName name) -> case Text.uncons selector of
        Just ('#', wanted) -> (== Just wanted) <$> named "id" node
        Just ('.', wanted) -> maybe False (elem wanted . Text.words) <$> named "className" node
        _ -> pure (name == selector)
      _ -> pure False
    -- An id or a class reaches the mirror as an attribute or as a property,
    -- depending on how the HTML was written.
    named property node = do
      attributes <- readIORef node.attrs
      let attribute = if property == "className" then "class" else property
      case Map.lookup (Nothing, attribute) attributes of
        Just v -> pure (Just v)
        Nothing ->
          Map.lookup property . (.values) <$> readIORef node.props <&> \case
            Just (ScalarText t) -> Just t
            _ -> Nothing

--------------------------------------------------------------------------------
-- Events
--------------------------------------------------------------------------------

-- | Run the listener an event is for, as the page's own callback would: on
-- the caller's thread, which hands the component's action to its tree's
-- loop. The mirror of the node it was heard on first takes the values the
-- page reports its form controls hold, since a reader typing changes them
-- without the program's doing, and the reconciler compares a @value@ it
-- renders with the element's. An event for a listener the program no longer
-- has (one whose removal crossed the wire after the event left) is dropped.
deliver :: Recorder -> EventMessage -> Event -> IO ()
deliver recorder message event = do
  attached <- IntMap.lookup message.listener <$> readIORef recorder.listeners
  for_ attached $ \a -> do
    node <- IntMap.lookup message.node <$> readIORef recorder.nodes
    for_ node (reported message.event)
    runRemoteDOM recorder (a.fire event)

-- | The values the event says its current target holds.
reported :: Aeson.Value -> RemoteNode -> IO ()
reported event node = case event of
  Aeson.Object fields
    | Just (Aeson.Object target) <- KeyMap.lookup "currentTarget" fields ->
        for_ [("value", text), ("checked", boolean), ("selectedIndex", int)] $ \(name, read') ->
          for_ (KeyMap.lookup (Key.fromText name) target >>= read') $ \v ->
            modifyProps node.props (Map.insert name v)
  _ -> pass
  where
    text = \case
      Aeson.String t -> Just (ScalarText t)
      _ -> Nothing
    boolean = \case
      Aeson.Bool b -> Just (ScalarBool b)
      _ -> Nothing
    int = \case
      Aeson.Number n -> either (const Nothing) (Just . ScalarInt) (floatingOrInteger n :: Either Double Integer)
      _ -> Nothing
