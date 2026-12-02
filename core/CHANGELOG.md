# Revision history for haskell-halogen-core

## Unreleased

Fixed: a controlled text field (`HP.value s.text` with
`HE.onValueInput Typed`) is no longer written by a render of a state that
has not seen the reader's key. The listener runs as the event is
dispatched, but its action can be queued behind other work of the
component, and that work's render wrote the old text back into the field
(`value` is compared with what the element holds). What that did depends
on the backend:

- On WebAssembly a key that finds the loop busy with a preempted render
  lets that render finish inside the key's dispatch, and the action runs
  after it, still inside the dispatch. No other key can come in between,
  so no key was lost, but the two writes of `value` put the caret at the
  end: a reader typing in the middle of a text went on typing at the end.
- On the JavaScript backend the listener does not wait: the browser can
  draw and dispatch the next key before the action runs. Keys typed in
  that window were typed onto the old text and lost, and the caret went
  to the end as well.
- An event the program itself dispatches during a render (from a child's
  `initialState`, say) has its action queued on both backends, with the
  same effect on the caret.

Now a form field's `value` is not written while an action one of its
own listeners raised waits to start; the action's own render, and every
later one, writes it as before, so an edit the component turns down is
still put back. A write skipped that way that no render has made by the
time the action's synchronous part has run (the action left the state as
it was, or was a key press the component ignores, or a memoized node
skipped the field) is made then, so that a value the program set in
between still reaches the field. An action that dispatches an event on
its own field (from an `H.sync`) runs that event's action inside it; the
write is made only once the outer action has run, so it cannot put the
old text back before the outer action stores the edit. A field that goes,
or whose component has closed, owes no write. A `value` dropped while
an action waits is a reset like any other write: the field keeps what the
reader typed until the action has run, and a `value` rendered again
before then replaces the reset; the reset is the empty text, written
like any other value, so in the in-memory DOM a field that dropped its
`value` holds `""` rather than no `value` property. If the thread
running a component's actions after a render is killed in one of them,
the others are handed to the loop's next thread rather than lost. Only `value` is held, and only on a field
whose value the reader types or picks: a `<textarea>`, a `<select>`, and
an `input` of any type but `button`, `submit`, `reset`, `image`,
`checkbox`, `radio`, `hidden` and `file`. The input's `type` is read
when the field first renders `value`; a later change of it is not
followed. Any other element's `value` (a `<button>`'s, an
`<input type=button>`'s) is written at every render as before, and
`checked` and `selectedIndex` are too. An element that is not such a field, or a field that has never
rendered `value`, holds nothing: its listeners hand on their actions as
before, after reading one reference the element's machine makes. A field
that has rendered `value` holds its actions for as long as it is there,
also while it renders none, so that a `value` rendered again is held. Components are written as before.

`Halogen.Query.Input.Input` has a new constructor, `FieldAction`, with
`FieldRelease`: an action of a form field that renders `value`, carrying
the calls the driver makes before and after it (`started`, `putBack`),
or instead of both when the component has closed (`abandon`). `Halogen.VDom.Driver`
makes it, and the driver handles it; a renderer of one's own that never
makes one, and code that only builds `Input`s, need not change. A match
on `Input` without a wildcard now needs a case for it.

`MonadAttributes` has two new methods, `countHeldActions` and
`setValueUnlessHeld`: each element's count of actions waiting to start
is kept by the backend, which checks it and writes `value` in one step,
so that no key typed between a check and a write is written over. It
answers `False` only when the count held the value. In a
browser the count is kept in JavaScript and the step is one call. The
in-memory DOM keeps it with the node's properties, in one reference, so
that the check and the write are one `atomicModifyIORef'`: `NativeNode`'s
`props` is now an `IORef MirroredProps` (the properties as `values`, and
the count as `held`), and `setMirroredValue` is its step, for a backend
that mirrors a page in memory; change the properties with `modifyProps`. Both methods have lifted defaults, so an
instance for a transformer needs nothing new; a backend of its own needs
both.

Fixed: on wasm, `onValueInput`, `onValueChange`, `onInputValueChange`,
`onChecked` and `onSelectedIndexChange` read the element's property when
the action first used the value, not while the event was dispatched:
`Data.Foreign.readProp` left the read in a thunk. An action queued behind
a render of an older state then carried the old text. `readProp` now
reads the property when its result is evaluated, as it does on the
JavaScript backend and natively, so the handlers take the value while the
listener runs. The value is still decoded only when the action uses it, so
an action that ignores it (`onValueInput (const Changed)`) is raised as
before when the element has no such property.

New: `Halogen.IO.Driver.runUIListening`, and in `Halogen.VDom.Driver`
`runUIListening` and `hydrateUIListening`: `runUI` and `hydrateUI` with a
listener on the tree's outputs that is subscribed before any of the
components' code runs. A subscription to the socket's `messages` can only
be made once `runUI` has returned, so it misses what the root raises while
it is being mounted: in its `Initialize`, and in what that starts and
finishes before the mount returns. The listener hears all of it. `runUI`,
`hydrateUI` and `messages` are unchanged.

`Halogen.Activity`'s `quiet` no longer waits for a counted pause
(`H.delayCounted`) asleep on a test's clock (`withTestClock`). Only the
test's `advance` can end such a pause, so a test that waited for quiet with
one asleep waited until its own deadline, and a test that did not care
about the pause (an autosave two seconds after a key) sat it out on the
real clock instead. Now a test advances the clock by the pauses whose work
it wants, and reads at quiet: `advance clock 0.2 >> waitQuiet`.

`Activity` has a new field, `asleep`: of the waiting fibers, those in a
counted pause asleep on a test's clock. A record literal of `Activity` needs
it (`asleep = 0` outside a test's clock). `awake` is `waiting` less
`asleep`, and the one rule for quiet is `idle a && awake a == 0`; a wait
for "done all it can while the test holds `n` answers" is
`running == 0 && awake a == n`.

A test that forgot to advance reads the program before the work after the
pause, and its read fails. `Halogen.Activity.Control.sleeping` (and
`sleepingHere`, for the clock the calling thread has open) lists the pauses
asleep on a clock, each with its component, its length and when it is due,
and `describeSleeping` says one in words:

```
Loading#3: a counted pause (delayCounted) of 5s, due at 5s on the test's clock, which is at 0s
```

`Halogen.Test.Native` names them when a selector finds nothing and when a
wait gives up. `settleHolding` settles with a counted pause asleep beside
the asks held. The trace has a new event, `CountedPause`, with each counted
pause's seconds and whether it sleeps on a test's clock: on the clock the
pause found, so that one made by a tree that outlived its bracket says the
real clock. The page's probe, `__halogenProbe.activity()`, answers with
`asleep` too, and sums it over the programs in the page, counting an answer
without it as 0. Every runtime that adds to the probe puts this sum on it,
whether it made the probe's list or found it, so a page where a runtime
from before `asleep` came first still sums it (`npm run test-probe`).

`Halogen.Machine` has `M.AskWith`, an ask for work that needs something made
in place first. Its first argument runs in place, as `M.Now` does, and may
change the state. The work gets what it made. Use it for a resource the
state must hold before the work starts: then the finalizer's step can
release it when the view closes during the wait. No event of the machine is
stepped between the two parts. If the first part throws, no work starts and
the failure is the ask's answer. `M.AskUnderWith` is the same under a key.

`Halogen.Test.Native` reads and waits on one view's own activity:
`T.activity view` and `T.waitActivity view test`. `Halogen.Activity` reads
every tree in the process, so views that run side by side would see each
other there.

`T.settle`, `T.settleHolding` and `T.waitHeld` now give up after 10 seconds,
and so does `T.waitActivity`. Before, a view that never settled hung the
test. The `Failure` says what the view is still doing, how many asks the
gates hold, and shows the view's HTML. `T.settleWithin`,
`T.settleHoldingWithin`, `T.waitHeldWithin` and `T.waitActivityWithin` take
another deadline, in seconds. A `T.within` around these waits is no longer
needed. `T.withinFor` is `T.within` with a deadline of the test's own, for
any other wait.

`T.pressWith` and `T.pressNodeWith` press a key with other keys held:
`T.pressWith [T.Ctrl] view "textarea" "Enter"`. The events say so in
`ctrlKey`, `shiftKey`, `altKey` and `metaKey`.

`Halogen.Latest` has `madeAfter` and `stillAnswerable`, for what a view
learns another way while a read is out, such as a push from a channel. Keep
it with a copy of the `Asks` from that moment. `madeAfter` says whether an
ask was made after that copy, so its answer already has what was learnt.
`stillAnswerable` says whether an ask made before the copy can still be
taken; when none can, drop what was kept.

`Halogen.Sync.getHTMLElementRef` reads a ref as an HTML element, as
`H.getHTMLElementRef` does, in code written against `MonadSync`.

`Halogen.Test.Native.waitHeld` waits until a gate holds the asks a test
expects. A killed ask leaves its gate a moment after its fiber stops waiting,
so after a step that kills an ask and makes another, `settleHolding` can
return too early. Wait with `waitHeld` there.

`Halogen.Machine` runs a component whose logic is a pure step: an event and
the model give a new model and a list of effects. You say how each effect is
carried out. `M.Now` runs in place and is written against `Halogen.Sync`, so
it cannot suspend. `M.Ask` starts work whose answer comes back later as an
event; a failure is an answer too. The work can only wait and answer: an
action of the component's monad (`M.run`), a child's answer (`M.child`), or
a pause (`M.delay`, `M.delayCounted`). `M.AskUnder` puts an ask under a key,
and `M.Cancel` stops every ask under it, so a debounce is a pause under a
key. `M.happen` steps the model and carries
out the step's effects, with no other event of the machine in between. An
event that an effect brings, such as a focus handler's, is stepped after
the step's effects. In a finalizer, use `M.finish`. The module's header has a
complete example. It is optional: a view with one ask is simpler as a plain
handler.

`HalogenM`'s `MonadTrans`, `MonadIO` and `MonadUnliftIO` instances are now
deprecated. `lift`, `liftIO` and `withRunInIO` still work, and each still
suspends the program. But each use now warns, and the warning names what to
write: `H.async` for an action that waits, `H.sync` for one that must run in
place, `H.asyncWith` for `withRunInIO`. A function that asks for `MonadIO m`
warns when a handler calls it directly: call it inside `H.sync` or `H.async`.
`UnliftIO`'s `try`, `catch`, `finally`, `bracket`, `MVar` functions and
`async` go through `withRunInIO`, so they warn too: write `H.try`, `H.catch`
and `H.finally`. A class of yours that has `MonadIO` as a superclass warns
at its `HalogenM` instance: drop the superclass, as `MonadStore` did.

A program leaves its tree's loop in two ways, and each now has a name.
`H.sync` runs an action in place: nothing else of the tree runs until it
ends. `H.async` suspends the program: the action runs on a thread of its own,
other events run meanwhile, and the program goes on later on a state that may
have changed. `H.asyncWith` is `H.async` with a runner for programs of the
component. The old names stay and mean the same: `H.liftEffect` is `H.sync`,
`lift` and `liftIO` are `H.async`, and `withRunInIO` is `H.asyncWith`. Nothing
has to change yet.

`H.try`, `H.catch` and `H.finally` catch a program's failures, before and
after an `H.async`. The second program of `H.finally` does not run when the
program is killed or its component goes away. Release what must be released
in `H.onFinalize`.

`H.send` tells a child something and does not wait for it. When it returns,
the child's handler has run up to its first `H.async`, or to its end. Two
sends reach the child in order.

`Halogen.Sync` is for code that must not suspend. Write it against the class
`MonadSync` instead of `HalogenM`: then it cannot call `liftIO`, `H.async` or
a query that waits. Its only instance is `HalogenM`, so a handler calls it
as it calls any program. Import it qualified.

`HalogenF`'s constructors `Lift`, `LiftEffect` and `Unlift` are now
`Async`, `Sync` and `AsyncWith`, after `H.async`, `H.sync` and `H.asyncWith`.
The constructors `Delay` and `DelayCounted` are now one, `Delay`, whose
first argument says whether the pause is `Counted` or `NotCounted`.
`H.delay` and `H.delayCounted` do not change. Code that matches on
`HalogenF`, such as an interpreter or a `hoist` of its own, must use the new
names.

`Halogen.Canvas`'s component now makes its event emitter in place, with
`H.sync`. Before, it suspended there, and other events could run first.
Mounting the canvas's backend still suspends.

The `MonadState` and `MonadDelayedState` instances of `DelayedStateT` now
exist only over `HalogenM`, which is what `Halogen.Component.Debounced` uses.
They no longer need `MonadUnliftIO` of `HalogenM`. Code that used
`DelayedStateT` over another monad must write its own instances.

`Halogen.Trace` reports an `H.sync` that held the tree longer than
`slowSyncThreshold` (50 ms) as `SlowSync`. A program that matches every
constructor of `What` must handle it. The clock is read only while someone
listens.

`Halogen` and `Halogen.Query` now export `sync`, `async`, `asyncWith`, `try`,
`catch`, `finally` and `send`. A module that imports `Halogen` without
`qualified` and uses `try`, `catch`, `finally` or `async` from another module
must hide them: `import Halogen as H hiding (try, finally)`.

`Halogen.Latest` keeps an old answer from replacing a newer one. A component
takes a ticket with `asking` when it starts an ask, and takes the answer with
`answered`. An answer is taken unless an answer to a later ask was taken
already. `supersede` drops every answer still out, for when the input changes.

`Halogen.Test.Native` is a harness for testing a component natively, on the
in-memory DOM. Mount a component with `withView`. It gets a page of its own,
so tests can run side by side. Click with `click`, type with `typeInto`, and
press a key with `press`. Wait for the program with `settle`. Read the tree
with `textOf`, `find` and `html`. A selector that finds nothing throws, and
the message shows the view's HTML. A click is the reader's whole click:
`pointerdown`, `mousedown`, `pointerup`, `mouseup` and `click`. It also does
what a browser does by default: it ticks a checkbox, checks a radio button,
and submits a form. A `Gate` holds the asks of a test's own backend until
the test answers them, and `settleHolding` waits until the program has done
all it can while they are held. The module needs no test framework.

`Halogen.Activity.waitActivityWith` waits for a reading and a value of the
test's own, read in `STM`, together. A socket has the same wait as
`waitActivityWith`. A change of the value wakes the wait. Code that builds a
`HalogenSocket` itself must now give this field too.

`N.disabledControl` (`N` is `Halogen.VDom.DOM.Monad.Native`) tells whether a
node is a disabled form control. A page sends no click to one.

A native test can now give each component a page of its own. Create a page
with `N.newPage`, make a container in it with `N.newContainerIn`, and mount
with `N.runMemDOMIn` (`N` is `Halogen.VDom.DOM.Monad.Native`). Each page has
its own document, which is also its window. Each page also has its own local
storage, session storage and IndexedDB. Events in one page do not reach
listeners in another, so tests can run side by side on threads of their own.
A tree stays in the page it was mounted in: its listeners, fibers and
finalizers see that page's window and storage.

Nothing changes for `runMemDOM` and `N.newContainer`. They use the ambient
page, one for the process, as before.

`MemDOM`'s constructor now holds a `ReaderT` over `IO`, and `Parallel MemDOM`
is now a `ReaderT` over `Concurrently IO`. Code that uses the constructor or
`Parallel MemDOM` directly needs updating.

`Halogen.Activity.Control` is how to control a program in a native test.
Inside `withHeldWaits`, the waits of the trees a test mounts (a component's
`lift` and `liftIO`, and a `withRunInIO` body) are held: the fiber counts as
waiting, as always, but the action does not start until the test lets it
with `release`, or makes it throw with `failWith`. `pending` returns the
waits held once the program has done everything it can without the test,
oldest first, each with the `Halogen.Trace` tag of the component that made
it, so a test can answer two requests in the order it chooses without a
backend of its own. Inside `withTestClock`, the trees' pauses sleep on a
clock that only `advance` moves, as fake timers do: each pause due by then
is woken in turn and the trees are let run before the next, so a ticker
ticks as often as its period fits and a pause armed by what woke is
honoured in the same `advance`. Both brackets control the trees mounted
inside them by their own thread, and nothing else: a program no test
controls pays one read of a reference per mount, and nothing per wait or
pause. When a bracket ends, what it still holds is let go (held waits run,
sleeping pauses sleep the rest of their time on the real clock).

`H.delayCounted` is a pause that counts as waiting, as `liftIO (threadDelay n)`
does, for the pause before work a test waits for (a debounce before a
request, an autosave), in seconds like `H.delay`; under a test's clock it
sleeps on that clock, which `liftIO (threadDelay n)` cannot. `HalogenF` has a
new constructor for it, `DelayCounted`, and `Halogen.IO.Driver.State`'s
`Tree` a new field, `control`; code that matches every constructor of
`HalogenF`, or builds a `Tree`, adds them. `H.delay` sleeps on a test's clock
too, and is still not counted.

`Halogen.Activity.waitActivity` returns once the program's reading satisfies a
predicate, woken by every change of what the reading is made of (a tree's
loop taken or given up, work queued, a fiber starting or ending a wait in a
`liftIO`, a tree mounted or disposed of) rather than asking every
millisecond; it has no deadline of its own, so a test wraps it in `timeout`.
`waitIdle` and `waitQuiet` are now `waitActivity idle` and `waitActivity
quiet`, with the same meaning and no polling. For a test that holds some of
what the program waits for (a backend whose answers it lets go one at a
time), "the program has done all it can while I still hold `n` answers" is
`waitActivity (\a -> a.running == 0 && a.waiting == n)`: after one answer is
let go, its fiber stays counted as waiting until its next step is queued, so
this returns only after that step has run, where `waitIdle` could return
before it was queued. A wait sleeps in STM, so in a browser it lets the page
run; with nobody waiting, a change costs one read of a reference more.
`waitReading` is the same wait for a reading that folds in state of its own
(haskell-halogen-remote's session uses it), and `waitsUnderWay` says how many
waits are under way.

`HalogenSocket` has a new field, `waitActivity`, the same wait on that tree's
own reading (its `activity` field, which was there already), so a test can
wait for its tree while others run beside it in the process. Code that builds
a `HalogenSocket` itself adds the field. A disposed tree's reading has
changed: it was nothing at all, and is now no tree, with what of the tree is
still at work, its finalizers' fibers waiting in a `liftIO` and what follows
those waits, until they end. So after `dispose`, `socket.waitActivity quiet`
returns once every finalizer has ended. `dispose` itself is unchanged: it
returns once every finalizer has run its synchronous part (which tests now
state, for two callers at once too), and does not wait for what a finalizer
waits for, so a finalizer that never ends does not hold up an unmount. A wait
on a disposed tree that has nothing left at work, whose predicate its last
reading does not satisfy, throws `ActivityEnded` instead of waiting for ever.
The process's `activity` does not count a disposed tree's finalizers, as
before. A fiber cancelled while it waits or pauses (its component gone, an
`H.kill`) no longer has its worker queue an empty step as it ends, which made
a tree read as running for a moment after it had read as quiet: a tree
disposed of while its fibers only pause is quiet when `dispose` returns, and
stays so.

A handler can declare two more kinds of match. `HE.within "a[href]"
HE.plainLeftClick` is for one handler on a container that hears the clicks
on the links inside it, as a page of rendered Markdown has: the event's
target is, or is inside, an element the CSS selector matches, inside the
listening element, and the inner match is judged on that element, so the
plain click is judged on the link (its `target`, its `download`), not on the
container. A link outside the listening element does not count, even when it
is the only one the selector finds; a target that is not an element starts
from its parent; a selector that does not parse matches nothing rather than
throwing (which on WebAssembly would end the program). A `within` inside
another looks for its element inside the outer one's. `HE.carrying
["Files"]` is for a drag or a paste that carries data of one of the types
its `dataTransfer` or `clipboardData` lists (`"Files"`, `"text/plain"`), so
a paste of files can be the component's and one of text the browser's. A
file's own media type is not one of the types. `EventMatch` gained the
constructors `Within` and `Carrying`: code that matches on it exhaustively
adds two cases.

A handler with a match now runs its function before the listener prevents
the default or stops the event, as a handler without one always has: a
function that reads the event in the listener (`Event.defaultPreventedNow`,
to leave alone a click something else prevented) sees it as the page
dispatched it, not as its own `HE.preventingDefault` left it. Before, such a
function always found the default prevented and made no action.

The reads a handler makes in its listener answer natively from an event made
from JSON (a test's, or one haskell-halogen-remote's client sent), so the
same handler gives the same answer there as in a page: `Event.target`, which
was `Nothing`; `Element.fromEventTarget`, which takes an object with a
`tagName` for an element; `Element.closestNow`, which answers from the
element's `closest` object by selector (there is no selector engine
natively); `Element.getAttributeNow`, from its `attributes` object;
`Event.defaultPreventedNow`; `DragEvent.dataTransfer` and
`ClipboardEvent.clipboardData`; and of a transfer, the new
`DataTransfer.types` (also in the browser, a pure read of what it carries)
and `DataTransfer.getData` (new, in the browser too), and its files'
`FileList.now`, `length` and `item`, and each file's `name`, `type`, `size`
and `lastModified`. A file's bytes are not there natively: `File.text` and
`File.bytes` give a promise rejected with `NotInBrowserError`, as every
promise natively does. `Element.closestNow` no longer throws for a selector
that does not parse, and finds nothing instead. `Element.fromEventTarget`
also takes, in a browser, an object with a `tagName` (an event a remote
client described, in haskell-halogen-remote's loopback). Natively,
`Data.Foreign.readProp` reads a JSON array as JavaScript does (its `length`,
its elements by index), and the new `Data.Foreign.readElements` lists an
array's elements.

The in-memory DOM's handles answer for themselves when a program uses the
`Web.*` types on them (haskell-halogen-jsbits' `withNativeObject`): a method that
returns nothing or a property's assignment is noted on the node, and
`Halogen.VDom.DOM.Monad.Native.performedOn` gives what was done to it, in
order (`Called "focus"`, `Called "showModal"`, `Assigned "title" "Notes"`),
so a native test sees that a component focused an element, opened a dialog
or set the title. A checked cast on one asks what the node is, so
`H.getHTMLElementRef` and `HTMLDialogElement.fromElement` find the element
natively, where before they gave `Nothing`; `Halogen.VDom.Types.elementInstanceOf`
is the table both this and haskell-halogen-remote answer from. The window's
`document` field gives the in-memory document. A call such as `focus` or
`showModal` is only noted (what is carried out and read is below).
`HTMLElement.focusWithoutScrolling` and `Element.scrollIntoViewBlock` are,
natively, `focus` and `scrollIntoView` with their options as JSON, for such
a value.

A native test can drive a component on the in-memory DOM as a page would,
and read what it rendered without a reader of its own.
`Halogen.VDom.DOM.Monad.Native.dispatch "click" (object ["button" .= 0])
node` dispatches an event at a node: its listeners run, then those of each
node around it, up to the document and the window when the node is in one,
before `dispatch` returns. A handler finds the node as the event's `target`
and its own element as its `currentTarget`, as handles of the tree; the
rest of the event is the JSON (`key`, `button`, `clientX`). `stopPropagation`
and `stopImmediatePropagation` (a handler's own, or `HE.stoppingPropagation`)
stop it, `preventDefault` (or `HE.preventingDefault`) is remembered and read
by `Event.defaultPreventedNow` in later listeners, and a handler's declared
match is judged on the tree: `HE.within "a[href]"` finds the link around the
target with the selector. `focus`, `blur`, `mouseenter`, `scroll` and the
other events a page does not bubble stay on their node, unless the JSON says
`"bubbles": true`; a click on a disabled `button`, `input`, `select` or
`textarea` (or one in a disabled `fieldset`) is not dispatched at all; an
event dispatched at a text node goes to its element. `dispatchOutcome` says
whether the default was prevented, how many listeners ran and whether the
click was on a disabled control. Nothing is done by default afterwards: to
type, a test sets the field's `value` and dispatches `input`. `event` still
makes a bare event from JSON, for a test that calls one listener itself.

`newContainer` makes a `div` in the ambient document's body to mount into:
what is rendered there is connected, and an event dispatched there reaches
the listeners a component put on the document or the window
(`HQE.eventListener`, `Halogen.Query.Event.Window`), so a popup that closes
on a press outside it or on Escape can be tested natively. An element made
with `newElement` is in no document, as before: nothing in it is connected,
and no event from it reaches a document. `ambientDocument` is that document.

The in-memory DOM's elements now answer, from the tree, what a component
reads of them through the `Web.*` types, where they read inert before:
`isConnected`, `contains`, `getAttribute`, `hasAttribute`, `closest` and
`querySelector`, `textContent`, `nextElementSibling`, a document's `body` and
`head`, and the pure `Element.closestNow` and `Element.getAttributeNow`. A
property a handler reads of its element (`HE.onValueInput` reads
`currentTarget.value`) is the node's property, or the one that reflects an
attribute (`href` from the `href` attribute, `disabled` from its presence).
An assignment is carried out as well as noted (`input.value_set`,
`el.textContent_set`, the document's `title_set`), and so are
`setAttribute`, `removeAttribute` and `remove`. A test that counted on such a
read being `False`, `Nothing` or empty on an in-memory node gets the tree's
answer now. `getAttribute` gives a property that reflects its attribute as
the attribute (`disabled` as `""`, `className` as `class`), but not `value`,
`checked`, `selected` or `muted`, which a page does not reflect. An event
made from JSON reads as before; haskell-halogen-remote's nodes answer what
they answered before.

`querySelector`, `querySelectorAll`, `textContent`, `attribute` and
`isConnected` in `Halogen.VDom.DOM.Monad.Native` read the tree in a test.
The selectors understood, there, by an element's `closest` and
`querySelector`, by a handler's `within`, and by the in-memory DOM's
`MonadBrowserDOM` `querySelector`, are a type, `*`, `#id`, `.class`,
`[attr]` and `[attr=value]` with `~=`, `|=`, `^=`, `$=`, `*=` and the `i`
flag, compounds of those, the descendant and child combinators, lists, and
`:not` of compounds. Any other selector throws a `JSError` naming it (a
`NotSupportedError` for CSS this does not understand, such as `:hover` or
`+`, a `SyntaxError` for what is not CSS), where before the in-memory
`querySelector` understood a tag, an `#id` or one `.class` and found nothing
for anything else.

Natively `Data.Foreign.readProp` asks a value that answers for itself
before it reads the JSON the value holds, and `Data.Foreign.nativeInvokeNow`
calls a method of such a value purely, as a pure read in a browser reads the
page when it is forced.

`HalogenSocket` has a fourth field, `activity`: what that tree alone is
doing, as `Halogen.Activity.activity` reads every tree of the process (one
tree until it is disposed of and none after, whether it is running, and its
fibers waiting in a `liftIO`). A program that runs several trees, such as a
server with one per connection, can tell whether one of them is busy. Code
that builds a `HalogenSocket` itself (a wrapper around another socket's
`dispose`, say) has to fill the field, usually with the wrapped socket's.

Child components under a memoized node (`HH.memoized`, `HH.lazy`) survive
the renders that skip it. Before, the first render of the parent that found
the node's argument equal finalized every child component in it, since a
skipped node does not visit its slots and a render takes a child it did not
visit for gone; memoizing a part of the page that holds components (cards,
each with a component in it) did not work. Now a skipped node's children
stay as they are, with their state, DOM, subscriptions and forks, answer
queries and raise outputs; they get no `Receive` while the node is skipped
(its argument is equal, so is the input it would give them), and are
reconciled as any others when it runs again. A memoized node inside a
skipped one, and one moved in a keyed list, keep theirs too.

`RenderSpec`'s `render` is given the render pass's child slots as a
`ChildSlots` record (exported from `Halogen.IO.Driver`) rather than a
function: `renderSlot` is the function it was, and `keepSlot` tells the pass
that a slot the render left unchanged still holds its child. A renderer of
one's own that renders every slot takes `renderSlot` from the record and is
otherwise unchanged. `Halogen.VDom.Thunk` has `buildThunkWith` and
`hydrateThunkWith`, which tell a `ThunkWatch` of each render that runs a
thunk and each patch that skips one.

`Halogen.Activity` says whether the program's mounted trees are busy:
`activity` gives how many trees are mounted, how many of them are running
work or have work queued, and how many fibers are waiting in a `liftIO`;
`idle` and `quiet` judge a reading, and `waitIdle` and `waitQuiet` poll until
one holds, for a test in the same process as the trees (a remote server's).
It reads the trees' own loops when asked rather than keeping counts beside
them, so it cannot drift, and a tree is counted from inside its first render,
so a mounted tree that reads as idle has rendered and run its `Initialize`.
A page that sets `globalThis.__halogenProbe = {}` before the program starts
gets `__halogenProbe.activity()`, a promise of the same reading, on both
browser backends: it is what `haskell-halogen-playwright` waits on after
every action. A page without it pays one read of a global per mount.

`H.delay` pauses a component's program for a `NominalDiffTime` (in seconds:
`H.delay 3`, `H.delay 0.2`) without the pause counting as waiting in
`Halogen.Activity`: while it sleeps the fiber is neither running nor waiting,
so `waitQuiet` (and a browser driver's) does not wait for it. Otherwise it is
`liftIO (threadDelay n)`: the rest of the tree goes on, and a killed fork or a
component that goes away ends the pause and whatever follows it. Write a pause
that only takes something off the screen or ticks (a "Saved" notice, a clock,
`forever (H.delay 1 >> tick)`) with `H.delay`, so that a test can see the
notice and a ticker does not keep the program from ever being quiet; keep
`liftIO (threadDelay n)` for a pause followed by work a test should wait for,
such as a debounce before a request. `HalogenF` has a new constructor,
`Delay`, which a program that matches on `HalogenF` itself must handle.

The Web types have fields, written with jsbits' `Halogen.JSBits.Fields`,
so that `OverloadedRecordDot` reads the platform directly:
`w.navigator.onLine`, `w.document.title_set "Notes"`, `w.history.go (-1)`,
`file.name`, `blob.text`. Each field is also a function in the module of its
type, meant to be imported qualified (`History.go`, `HTMLDocument.setTitle`),
and natively each gives its inert answer, as the other bindings do. The
fields are the ones applications have needed so far, not the whole platform:

- `Window`: `document`, `navigator`, `history`, `location`, `crypto`,
  `console`, `isSecureContext`, `innerWidth`, `innerHeight`, `print`.
- `HTMLDocument`: `title` (writable), `cookie` (writable),
  `visibilityState`, `baseURI`, `fullscreenElement`, `querySelector`,
  `getElementById`, `exitFullscreen` (awaited).
- `Element`: `textContent` (writable), `getAttribute`, `hasAttribute`,
  `closest`, `querySelector`, `scrollIntoView`; `HTMLElement`: `focus`,
  `blur`, `click`.
- `Event`: `type_`, `target`, `currentTarget`, `defaultPrevented`,
  `preventDefault`, `stopPropagation`, `stopImmediatePropagation`;
  `KeyboardEvent`: `key`, `code`, `altKey`, `ctrlKey`, `metaKey`,
  `shiftKey`, `isComposing`; `MouseEvent`: `clientX`, `clientY`, `button`
  and the four modifier keys; `DragEvent`'s `dataTransfer` and
  `ClipboardEvent`'s `clipboardData`. An event made from JSON gives its
  keyboard and mouse fields and its `currentTarget` natively, as before.

New types, each in a module of its own: `Web.HTML.Navigator` (`onLine`,
`clipboard`), `Web.Clipboard` (`writeText`, awaited), `Web.Crypto`
(`randomUUID`), `Web.Console` (`warn`), `Web.HTML.History` (`length`,
`state`, `go`, `back`, `forward`, `pushState`, `replaceState`),
`Web.HTML.Location` (`href`, writable, `origin`, `pathname`, `search`,
`hash`), `Web.Event.CustomEvent` (`detail`), `Web.HTML.Event.DataTransfer`
(`files`), `Web.File.FileList` (`length`, `item`, and `items`),
`Web.File.File` (`name`, `type_`, `size`, `lastModified`, `text`, `bytes`),
`Web.File.Blob` (the same, and `fromBytes`; `bytes` is the browser's
`Blob.bytes()`, which Chromium 132, Firefox 128 and Safari 18 have, and an
older browser rejects as a `JSError`), `Web.URL` (`parse`, the parts
of an address, `createObjectURL`, `revokeObjectURL`),
`Web.HTML.HTMLDialogElement` (`open`, `show`, `showModal`, `close`),
`Web.HTML.HTMLInputElement` (`value`, writable, `files`) and
`Web.HTML.HTMLElement`. Checked casts ask the browser what a value is and
give `Maybe`, natively `Nothing`: `fromEvent` in each event module,
`fromElement` for a dialog, an input and an HTML element, and
`Web.DOM.Element.fromEventTarget`.

More of the platform, for what an application's own JavaScript did in a line
each: `Web.HTML.Window.window`, the window itself in `IO` for a program that
only runs in a browser, and the window's `getSelection` and `caches`;
`HTMLDocument.head`, `body`, `activeElement`, `createElement`, `createRange`
and `execCommand`; `Element.isConnected`, `nextElementSibling`,
`setAttribute`, `contains`, `appendChild`, `remove`, `requestFullscreen`
(awaited) and `scrollIntoViewBlock`, which says where in the viewport;
`HTMLElement.focusWithoutScrolling`; `HTMLInputElement.select`;
`Web.HTML.HTMLTextAreaElement` (`value`, `selectionStart`, `selectionEnd`,
all writable); `EventTarget.dispatchEvent` and `Web.Event.Event.newEvent`;
`FocusEvent.relatedTarget`; `TouchEvent.touches`
and `changedTouches`, with `TouchList` (`length`, `item`) and `Touch`
(`clientX`, `clientY`); `Web.DOM.Range` (`selectNodeContents`),
`Web.Selection` (`removeAllRanges`, `addRange`) and `Web.Cache`
(`CacheStorage.keys` and `delete`, awaited). Four reads are pure, for a
handler that decides in the event's listener, where `handler'` gives it a
pure function of the event and the browser can still be kept from the event's
default: `Element.closestNow`, `Element.getAttributeNow`,
`Event.defaultPreventedNow`, `FileList.now` (the files copied out when
forced, since a drop's list empties once the drop is dispatched) and
`TouchEvent.firstChangedTouch`. `History.pushState` and `replaceState` take
the address as a `Maybe`, `Nothing` keeping the page's.

The functions that were there keep their types: `Web.HTML.Window`'s
`innerWidth`, `innerHeight` and `locationHash`, `Web.HTML.HTMLDocument`'s
`cookie`, `setCookie` and `visibilityState`, and `Web.Event.Event`'s
`preventDefault` and the two others still take any `MonadIO`, and read the
fields now. `jsbits/web_event.js` is gone and `jsbits/web_browser.js` keeps
only what has logic of its own (the stores, the frame clock, the UUID that
works outside a secure context).

Some modules export more names than before, which can meet a name of the
importing module's when it is imported whole and unqualified:
`Web.Event.Event` exports `type_`, `target` and `defaultPrevented`,
`Web.DOM.Element` the element's functions (`textContent`, `getAttribute`,
`closest` and the rest, as `Test.Hspec.Halogen` also has some), the event
modules `fromEvent`, and `Web.DOM.Internal.Types` and
`Web.Event.Internal.Types` now have export lists (the same names as
before). Import them qualified, or name what you use.

Standalone WASI prerenderers can use `Halogen.Static` and MemDOM by enabling
the `wasi` flag in core and jsbits. The browser build remains separate.

- The element rows of `DOM.HTML.Indexed` (`HTMLdiv`, `HTMLinput` and the
  others) and of `Halogen.Svg.Indexed` (`SVGsvg`, `SVGcircle` and the
  others) are now sorted lists of labels, `R '[ "accessKey" :-> Text, ... ]`,
  and no longer chains of the attribute groups joined with row-types' `.+`.
  Each row has the same labels and types as before, so code that
  type-checked still does, unchanged. What changes is compile time. The
  type checker reduced an element's chain of `.+` again at every element of
  that kind, and an element without properties (`HH.div [] [...]`, which
  the `hh` quoter writes for a tag without attributes) cost about 70 ms of
  type checking. A module of 200 such elements now type-checks in 0.2 s
  instead of 14 s. The rows are still written as before, with the groups,
  inside one Template Haskell splice per module, `$(flatRows [d| type
  HTMLdiv = Interactive ("onScroll" .== Event) ... |])`: the new
  `Halogen.Row.TH.flatRows` turns each definition into its sorted list when
  core is compiled. It and `flatRow`, for a single row, are exposed for
  rows of elements of your own. The groups (`GlobalAttributes`,
  `MouseEvents`, `Interactive` and the others) are unchanged.
  `haskell-halogen-core` now depends on `template-haskell`.
- `Halogen.HTML.Core.withProps` gives the element a piece of HTML is more
  properties, before its own, so that of two with the same name the
  element's own still wins: it adds what the element does not say and
  changes nothing it does. It is for marking HTML someone else built,
  whatever its properties are or however they were written (the tutorial
  marks each element of the reader's code with the line that built it this
  way). A text node and a slot have no properties and are left as they are.
- A browser that refuses its storage no longer stops the program on wasm.
  A write past the quota, or any use of a store the browser denies the page
  (a strict private window, storage blocked for the site), threw a
  JavaScript exception out of a synchronous import, which the wasm runtime
  cannot turn into a Haskell one, so it crashed, `catch` or not. Now
  `writeStorageItem` and `removeStorageItem` throw an `IOError` the program
  can catch, on both browser backends, and a store the page cannot read
  reads as empty.
- Natively an event built from JSON has properties to read, so the handlers
  that read their event work under the in-memory DOM as in a page:
  `HE.onValueInput`, `HE.onValueChange`, `HE.onChecked`,
  `HE.onSelectedIndexChange`, `Web.Event.Event.currentTarget` and
  `KeyboardEvent.key` and `code`. `Data.Foreign` is real natively over the
  value `haskell-halogen-jsbits` now keeps (a `Dynamic`): `readProp` reads a
  property of an aeson `Object` the value holds, `foreignToString`,
  `foreignToInt` and `foreignToBool` read a held `Text`, `Int` or `Bool` or
  the matching JSON scalar, and anything else reads as before (`Nothing`,
  empty, 0, `False`). Natively `toForeign` and `unsafeFromForeign` ask for
  `Typeable`, and `unsafeFromForeign` of a value that holds another type
  throws an `ErrorCall` naming both; on the browser backends nothing
  changes. `Halogen.VDom.DOM.Monad.Native` has `event`, which makes the
  `Event` a test fires from JSON (`N.event (object ["currentTarget" .=
  object ["value" .= "hi"]])`), and keeps its nodes and listeners in their
  handles' values rather than coercing the handles: `toNative` and
  `fromNative` are now the methods of a class, `NodeHandle`, with an
  instance for each DOM handle (`Node`, `Element`, `HTMLElement`,
  `Document`, `HTMLDocument`, `Window`, `EventTarget`), and a test that
  fired a listener with `unsafeCoerce ()` should fire it with an event made
  with `event`, or with `Event (toForeign ())`.

- Natively `MouseEvent.clientX` and `clientY` read the event's properties
  too, so a click handler that asks where the click was gets the position
  an event built from JSON says (a remote client's, a test's) rather than 0;
  an event that does not say still reads as 0. `Data.Foreign` has
  `foreignToNumber`, which reads a number as a `Double` on every backend
  (natively a held `Double` or `Int`, or a JSON number).

- A program can watch what its component trees do. `Halogen.Trace.subscribe`
  takes a listener, which every tree of the program then tells, as it
  happens, of each component made (`Mounted`), initialized and finalized,
  each render and how long it took, each action handled, state change,
  query answered and output raised, and each subscription and fork. An
  event says which component it is about with a `Tag`: an id unique in the
  program, the parent's id, and a label, which is the name of the state's
  type (`Example.Counter.State`) unless `H.named "Counter"` gives the
  component another. A state change carries the new state as a `Dynamic`,
  and `Trace.restoreState` puts such a state back into its component, which
  renders it as a `put` would; `Trace.rootNode` finds the DOM node a
  component stands for on the page. With no listener the driver builds no
  event and keeps no registry of components, so a program that does not
  listen pays a read of a reference at each place it would report from.
  Only components made while someone listens can be restored or found:
  listen before mounting. `haskell-halogen-devtools` shows the trace in a
  panel over the page, and `hspec-halogen` prints its last events when a
  test fails.

- `H.mkComponent` and `H.component` ask for `Typeable` of the component's
  state, for the label and for the states a trace carries. A state declared
  with `data` or `newtype` has it already; a component whose state's type
  has a type variable in it (`H.Component q (Form a) o m` with a
  `State a`) needs `Typeable a` in its signature. A state that mentions the
  component's monad (one that keeps an `m` action, a component, or HTML of
  `m`'s) cannot reasonably ask for `Typeable m`: build such a component
  with the constructor instead, `H.Component H.ComponentInfo {label =
  "Widget", stateType = Nothing} (H.componentSpec initialState render &
  H.onAction handleAction)`, and the trace counts what it does without
  carrying its states. `Halogen.Portal`, `Halogen.Canvas`, material's lists
  and tabs, custom elements' wrappers and hooks components are built so.
  The action's type is not asked for, so a component that handles no
  action still compiles as it did. `Halogen.Component.Debounced`'s two
  functions ask for `Typeable` of the state too. Code that matches or
  builds the `Component` constructor gets its first field, the
  `ComponentInfo`, and `H.hoist` keeps it.

- `Halogen.IO.Driver.RenderSpec` has a field `rootNode`, the DOM node that
  stands for a component's rendering (for `Trace.rootNode`): a render spec
  of one's own whose output is not the DOM's gives `\_ -> pure Nothing`.

- A component is built from its handlers: `H.component initialState render
  [H.onAction handleAction, H.onInitialize start]`, with `H.onQuery`,
  `H.onFinalize` and `H.onReceive` for the rest, in any order. Each
  handler answers one of the five things a component is asked to do and
  leaves the others alone, so a component with nothing to handle is
  `H.component initialState render []`. Arriving, going and new input are
  handled by a `HalogenM` program, not by an action the component has to
  have a constructor for: `H.onInitialize (handleAction Initialize)` keeps
  the old shape where it is wanted. `H.componentSpec initialState render`
  is the same with the handlers added by `Data.Function`'s `&` and
  `mkComponent` at the end. `mkComponent`, `ComponentSpec`,
  `mkEval`, `defaultEval` and `EvalSpec` stay as they were, for an `eval`
  written as one function. The tutorial, the examples and the packages'
  own components use the new form. A module that imports `Halogen`
  unqualified and names something of its own `component` must now hide
  the new one.

- A component moved to another monad with `H.hoist` (every component of a
  tree hoisted from an application's `ReaderT`, say, or from
  `haskell-halogen-store`'s `StoreT`) no longer renders again after a
  `get`, a `gets` or any other state operation that leaves the state as it
  was. The hoisted program handed the state back as a new, unevaluated
  value, which the driver could not tell from a changed one; it is now
  handed back as the value it was.

- A subscription's action now runs nested in the synchronous effect that
  dispatched its event, as an element's own handler's does: a component
  that subscribes to a DOM listener (`Halogen.Query.Event.eventListener`,
  the emitters of `Halogen.Query.Event.Window`, or any emitter fed from a
  `mkEventListener` callback) and dispatches an event to it from
  `H.liftEffect` (`element.click()`, `dispatchEvent`) has the action handled
  before the dispatch returns, so the effect sees what the action did, and
  `preventDefault` or `stopPropagation` in the action, in `H.liftEffect`,
  still takes effect: a checkbox clicked that way stays unchecked. Before,
  the action was queued until the effect's action had ended, after the
  browser had acted on the event. This holds on both browser backends. Only
  a notification the page makes, from a callback it calls while it
  dispatches, is nested so: a notification from a `liftIO` body, a timer
  (`Window.interval`) or any other thread of the program is still queued
  behind the work under way, as before, since that thread is not under the
  effect and its action would run beside it rather than inside it.
  Natively nothing changes: an event an effect dispatches into the
  in-memory DOM was already handled on the loop's own thread, nested.

- On WebAssembly an event's action now runs inside the browser's dispatch
  of the event also when the tree's loop was busy with work the scheduler
  had preempted between two of the page's tasks, such as a long render the
  event arrived in the middle of: the event's listener lets that work
  finish, inside the dispatch, and then runs the action there, so
  `preventDefault`, reading a form's value or focusing from `H.liftEffect`
  in the action is still in time. The page waits for that work inside the
  dispatch, and work that mostly computes, rather than changes the page,
  can take a few times as long to finish this way, since each turn hands it
  only a short slice. An event a synchronous effect dispatches (an effect
  that clicks an element) is handled nested in the effect, as before. An
  event dispatched from the loop's own work outside an effect (a render
  that focuses an element), and every loop busy outside an effect on the
  JavaScript backend, still has its action queued until the dispatch is
  over; `HE.preventingDefault` and `HE.stoppingPropagation`
  remain the way to prevent the default or stop propagation in every case.

- `Halogen.Query.Event.Window` has emitters for what happens to the page
  as a whole, for a component to subscribe to rather than render a handler
  for: `keyDown` and `keyUp` anywhere on the page, `mouseMove`,
  `mouseDown` and `mouseUp`, `resize` (the viewport's new width and
  height), `visibility` (the document's `VisibilityState` each time the tab
  is hidden or shown), `online` (`True` and `False` as the browser goes
  online and offline), and `windowEvent` and `documentEvent` for any other
  event type, with a function that picks the events wanted. There are two
  clocks as well: `interval`, a tick every so many milliseconds from a
  thread of its own, which keeps to its start rather than drifting and
  skips ticks a slow handler had no time for, and `animationFrame`, the
  time of each frame the browser draws. Every one of them is an
  `Emitter IO`, which `H.subscribe` and the hooks' `subscribe` take as it
  is: those that listen to the page are made in the component's monad,
  best with `H.liftEffect` (`keys <- H.liftEffect Window.keyDown`), so
  that the subscription is in place once the component's `Initialize`
  has run its synchronous part, as `lift` would leave it until after a
  wait; the clocks are plain values
  (`H.subscribe (Tick <$ Window.interval 1000)`). Each subscription is a
  listener, frame request or thread of its own that unsubscribing takes
  away, so a component that goes away leaves nothing behind. Natively the
  page's emitters listen on the in-memory window, where nothing dispatches
  the page's events, and `animationFrame` never fires; `interval` ticks on
  every backend.
- `Web.UIEvent.KeyboardEvent` reads an event's `key` (what the key means,
  `"a"` or `"Enter"`) and `code` (which physical key it is, `"KeyA"`),
  and `Web.UIEvent.MouseEvent` its `clientX` and `clientY`, where in the
  viewport the pointer was. Both modules now have export lists, which
  export what they did before and these; code that imports either of them
  whole and has a `key`, `code`, `clientX` or `clientY` of its own may now
  have to hide the new names or import the module qualified.
- `Web.HTML.HTMLDocument.visibilityState` reads whether the page can be
  seen, a `VisibilityState` (`Visible` or `Hidden`, from the new
  `Web.HTML.HTMLDocument.VisibilityState`). `Web.HTML.Event.EventTypes`
  has `resize` and `visibilitychange`.

- A `ref` now follows its prop on an element a render keeps and patches.
  When the same element went from `HP.ref a` to `HP.ref b`, `getRef b`
  answered `Nothing` and `getRef a` went on answering the element; when
  the `ref` prop was dropped from an element that stayed, its label went
  on holding the element until the element itself was removed. A patch
  now records the element under the new label and clears it from the old
  one, and clears the label of a prop that goes. Adding a `ref` prop to an
  element that stays already recorded it, and still does. Nothing in the
  API changes; a function given to `Halogen.HTML.Core.ref` is now also
  called on every patch of its element, with `Removed el` from the old
  function and then `Created el` from the new one, which the driver turns
  into the same entry when the label has not changed.
- A `ref` on a keyed element now follows the element that replaces it.
  When a keyed child carrying `HP.ref label` was replaced by one under a
  new key with the same label, the component was left with nothing under
  the label, and every later `getRef`/`getHTMLElementRef` answered
  `Nothing`: the reconciler builds children under new keys before it
  removes those whose keys went, so the old element's removal came last
  and cleared the entry the new one had just written. A removal now clears
  the label only if it still holds the element that goes. This changes
  three public types. `Halogen.Query.Input.RefUpdate` carries the
  `ElemRef Element` (`Created el` or `Removed el`, from
  `Halogen.VDom.DOM.Prop`) instead of a `Maybe Element`, and
  `Halogen.HTML.Core.ref` takes a function of it, so the removed element
  is passed on rather than dropped. `MonadDOM` has a new method,
  `sameNode :: DomNode m -> DomNode m -> m Bool`, whether two handles are
  one node (`===` in a browser, the node's identity in `MemDOM`); a
  `ReaderT` or `IdentityT` instance gets it lifted, and a backend of your
  own has to answer it. And `Halogen.IO.Driver.RenderSpec` has a new field,
  `sameElement :: Element -> Element -> m Bool`, which
  `Halogen.VDom.Driver`'s render spec answers with `sameNode`; a render
  spec of your own that makes no elements (a test's, say) can answer
  `\_ _ -> pure False`, since it is never asked.
- Native HTML serialisation (`renderToText` and `Halogen.Static`) builds
  markup with a text builder, converting to strict `Text` once at the end,
  instead of copying each subtree at every ancestor. Escaping copies runs
  of ordinary text together rather than allocating one `Text` per character.
  The result type and HTML output are unchanged. A native `render-to-text`
  Cabal benchmark measures render time and allocation; see `bench/README.md`.
- A page served over plain HTTP (not a secure context, so its
  `crypto.randomUUID` is missing) no longer fails with
  `TypeError: globalThis.crypto.randomUUID is not a function` when it asks
  `MonadUUID` for a UUID, as a component does when it starts: the browser
  backends make an RFC 4122 version 4 UUID from `crypto.getRandomValues`
  there, without changing the page's `crypto`.
- A component's `Initialize` that waits (in `lift`/`liftIO`, or for a query
  to answer) now holds up only itself. A component counts as initialized
  once its `Initialize` has run its synchronous part, up to its first wait
  or its end: then the outputs it and its children raised meanwhile are
  delivered, its parent's `Initialize` starts, and the rest of the
  `Initialize` goes on while the tree does. The children's synchronous
  initialization still comes before the parent's. The program whose
  `modify` rendered new components goes on once they have run their
  `Initialize` up to its first wait, and `runUI` and `hydrateUI` return
  then too. This differs from purescript-halogen, which this driver
  followed until now: there, a component's initializer waits for its
  children's to end, and the program that rendered them and the mount wait
  for all of them. So one island of a page whose `Initialize` loaded
  something for seconds kept every ancestor made in the same render from
  answering queries and delivering outputs, held the action whose `modify`
  showed the page, and, on the first page, kept the root's own
  `Initialize` (and the router subscription it made) from running: a link
  clicked meanwhile changed the address and nothing else. Code that relied
  on a component having loaded once its parent's `Initialize` runs, or
  once the `modify` that created it or `runUI` returns, should ask it
  instead, with a query that waits until it has loaded (keep what loads in
  a fork or in its state, and have the query wait for it). A query to a
  component whose `Initialize` waits is answered as usual meanwhile.
  `Halogen.Static` still renders a page once every `Initialize`, and those
  of the components they render, has ended; nothing else waits for that.
- `Halogen.HTML.Events.preventingDefault` and `stoppingPropagation` wrap an
  event handler so that, whenever it makes an action, the event's default
  is prevented, or its propagation stopped, in the event's listener itself,
  while the browser is still dispatching it:
  `HE.preventingDefault (HE.onSubmit (const Save))`. A handler that makes
  no action (a key handler that ignores the key) leaves the event alone.
  Calling `preventDefault` from the action instead, in `H.liftEffect`, is
  only in time when the action runs inside the dispatch, which it does not
  always (see the entry above): when the loop is busy and its work cannot
  finish inside the dispatch, the action is queued and runs after the
  browser has followed the link, submitted the form or typed the key. Use
  them for a form's submit, a keyboard shortcut and a link of your own;
  `Halogen.Router`'s links do. `H.liftEffect` itself is unchanged.
- `Halogen.VDom.DOM.Prop.Handler` carries `HandlerOptions` (whether to
  prevent the default, whether to stop propagation; `handlerOptions` for
  neither) between the event type and the function, so code that builds or
  matches a `Handler` itself changes; `Halogen.HTML.Core.handler` is as it
  was, and `Halogen.HTML.Core.withHandlerOptions` changes a handler's
  options. `buildProp` asks for `MonadIO`, which every DOM monad has.
- A handler can declare, as data, which events it makes an action for:
  `HE.matching` with `HE.keys ["/", "Escape"]`, `HE.keysWith` (keys with
  modifiers, `(keyMatch "s") {ctrlKey = Just True}`), `HE.plainLeftClick`
  (a click the browser would follow in this tab) or `HE.anyEvent`. A handler
  with a match is asked only about the events that match, and
  `HE.preventingDefault` and `HE.stoppingPropagation` apply to every event
  that matches, whether or not its function then makes an action; one
  without behaves as before. In a page that only says ahead of time what the
  function would decide; it matters where the page is not the program's,
  under haskell-halogen-remote, whose client reads the match while the page
  dispatches the event, so that `HE.preventingDefault
  (HE.matching (HE.keys ["/"]) (HE.onKeyDown (const Search)))` keeps the
  slash from being typed over the wire too, and sends no other key.
  `HandlerOptions` gained the field `matching` (`Nothing` for no match), and
  the types, `EventMatch` and `KeyMatch`, are in the new module
  `Halogen.VDom.DOM.HandlerOptions` (re-exported by
  `Halogen.VDom.DOM.Prop`, as `HandlerOptions` is), with `matchesEvent` and
  `isPlainLeftClick`, which reads a click natively from the event's JSON
  too. Code that builds `HandlerOptions` with its constructor adds the field;
  `handlerOptions` with a record update needs no change. `MonadDOM` gained
  `setListenerOptions`, which the listener calls after adding a listener
  whose handler declares anything and whenever a patch changes it; it does
  nothing unless a backend says otherwise (remote's does), and `ReaderT`'s
  and `IdentityT`'s instances pass it on, as a transformer of your own over
  a backend should.
- New module `Web.Storage.IndexedDB`: a key-value store over the browser's
  IndexedDB, for what is too big, too binary or too much for
  `Web.Storage.Storage` (an offline cache, a document and its attachments).
  A `Database` names a database, its version and its stores (`StoreName`);
  stores are made when the database is created or opened at a later version,
  so adding one is a version bump. The class `MonadIndexedDB` has `get`,
  `put`, `delete`, `keys`, `getAll` and `clear` on one store, with keys of
  `Text` and values of `ByteString` kept as a `Uint8Array` (never base64),
  `writeMany`, which makes writes and deletions in several stores in one
  transaction, all or none of them, and `deleteDatabase`. `getItem`,
  `setItem` and `getAllItems` read and write values through
  `StorageSerialize`, as `Web.Storage.Storage` does, and `itemWrite` and
  `itemDeletion` make `writeMany`'s writes. Every call waits for the
  browser, so call it from a component's `lift`, not from `H.liftEffect`.
  What fails is thrown as an `IndexedDBError`, saying which database and why
  (`Unavailable`, `UpgradeBlocked` by another tab, `VersionTooLow`,
  `StoreNotFound`, `QuotaExceeded`, `NotBytes`, or the browser's own error).
  `BrowserDOM` has an instance on both browser backends, which keeps one
  open connection per database and closes it when another tab upgrades the
  database (natively it fails with `Unavailable`); `MemDOM` has one that
  keeps every database in memory, shared by the whole process as the
  browser's are by an origin, and behaves the same; `ReaderT` and
  `IdentityT` lift it, and so can any transformer, with an empty instance.
  The browser instance waits for each operation through
  haskell-halogen-jsbits' `Halogen.JSBits.Promise.await`, which hands back
  a rejection as a value, and turns that rejection's name and message into
  the `IndexedDBError`, so the same failure reads the same on WebAssembly
  and on the JavaScript backend.

- `Halogen.IO.Util.keepForNextRun` and `endPreviousRun`, for a program that
  is run again on the same page, as browser GHCi's `:main` runs it: the page
  and the runtime stay from one run to the next, and with them the last
  run's tree, still mounted, its subscriptions, forks and timers going. A
  `main` that starts with `endPreviousRun` and hands `keepForNextRun` how
  to end what it starts (the socket's `dispose`, and whatever else outlives
  the tree, such as a router's listener) ends the last run properly before
  starting its own: the tree's finalizers run, what it started ends and its
  root leaves the page. With nothing kept, `endPreviousRun` does nothing,
  so a program run once, anywhere else, is unaffected but for the one
  action it keeps.
- On the JavaScript backend, hashing a `Text`, a `ByteString` or a
  `ShortByteString` with hashable (a `HashMap Text`, a row-types `Rec`)
  no longer fails with `h$hs_XXH3_64bits_withSeed_offset is not defined`:
  `jsbits/polyfills.js` provides the XXH3 functions hashable calls in C, as
  a port of XXH3-64 that gives the same values as the C (see
  `POLYFILLS.md`). Every program linking core gets them unless the
  `js-polyfills` flag is off.
- `Halogen.Canvas.Properties.alpha` (`Alpha`): how opaque an element is,
  from 0 to 1, multiplying the alpha of its own colours and passing on to
  everything inside it, so a sprite, a label or a whole group can fade in
  and out, which `FillStyle` and `StrokeStyle` could not do. An element
  without it is opaque, as before.
- New module `Halogen.Static` (native only): `renderToHtml` renders a
  component to HTML with no browser, for a page a server sends or a build
  writes out ahead of its program. It is full server-side rendering: the
  component is mounted with the browser's driver into an in-memory document,
  its children and slots are built and its `Initialize` (and its
  children's) run to the end, `liftIO` included, before the HTML is taken;
  then the tree is disposed of, so its subscriptions end and its finalizers
  run. `renderToHtmlWith` does the same for a component in an application
  monad over `MemDOM`, given how to run it, and `fillMountPoint` puts the
  HTML into a page's empty `<div id="…"></div>`. A component that does
  browser things when it starts asks `Halogen.JSBits.inBrowser` first.
  `Halogen.VDom.Driver` exports `renderSpec` (and `RenderState`), which
  `Halogen.IO.Driver.runUI` takes to render into a document of one's own.
- `Halogen.VDom.DOM.Monad.Native.renderToText` writes what the browser
  would have to parse to build the same tree, and its output changes
  accordingly. Properties are written as the attributes they reflect
  (`className` as `class`, `htmlFor` as `for`, `tabIndex` as `tabindex`,
  boolean ones such as `checked`, `disabled`, `selected` and `hidden` as an
  attribute's presence, numbers as JavaScript's `Number::toString` spells
  them: `1`, `0.1`, `1e-7`, `1e+21`), where they used to be left out; a
  property and an attribute of the same name are written once, with the
  property's value. A `textarea`'s `value` is written as its text and a
  `select`'s marks the option it picks (an option without a `value` is
  matched by its text with ASCII white space collapsed, a non-breaking
  space kept, as in a browser). A property HTML has no attribute for
  (`selectedIndex`, a custom element's) is still left out. Two adjacent
  text nodes are separated by an empty comment, `<!---->`, so that a
  client adopting the page can tell where one ends, except in `script`,
  `style` and the other raw-text elements, where the comment would be
  text. No `xmlns` is made up for an `svg` or a `math` element, whose tag
  is what gives it its namespace, and an XLink attribute is written
  `xlink:href` where it was written with its namespace's URI. `>` and
  non-breaking spaces are escaped in attributes, and non-breaking spaces
  in text, and a carriage return in either is written `&#13;`, which the
  parser would otherwise turn into a line feed; the text of `script`,
  `style` and the other raw-text elements is no longer escaped, a newline
  that starts a `pre` or a `textarea` is kept, and `param`, `basefont`,
  `bgsound`, `frame` and `keygen` are written without an end tag, as the
  other void elements are.
  What no markup can parse back into is refused with an error naming it,
  so that a prerender fails rather than ship another page: a `plaintext`
  element; a raw-text element (`script` and `style` included) whose text
  holds its own end tag, which a script that needs one in a string writes
  `<\/script` itself; U+0000 in text or an attribute; an element in a
  namespace other than HTML's, SVG's and MathML's; and an element the
  parser would not make where it is (an SVG element outside an `svg`, a
  MathML one outside a `math`, HTML inside either other than at an
  integration point such as `foreignObject`). The haddock lists what HTML
  can only approximate until the program has started (a `select` whose
  value matches no option, a `tr` straight under a `table`), and says
  where the line is drawn: the markup is written as the browser's fragment
  serialisation writes it, and a tree the parser would build differently,
  an empty text node or a `p` holding a `div` for instance, comes back
  different. Snapshot tests over `renderToText` may need
  their expected HTML updated.
- In the in-memory DOM, setting an element's text content replaces its
  children with one text node (none for empty text), as in a browser,
  where it used to change nothing a serialisation could see.
- `Halogen.VDom.Driver.hydrateUI`, with `runUI`'s signature, mounts a
  component into a container that already holds its HTML, such as a page
  `Halogen.Static` rendered, and adopts the nodes it finds there instead of
  building its own: what the page shows stays on the page, and the program
  attaches its listeners and sets the properties HTML cannot carry. Child
  components adopt what is in their slots. Nothing a page holds is an
  error: a node of another kind or tag is replaced, a missing one built, a
  surplus one removed, a differing text set, a slot the page has nothing in
  filled, and the comments `renderToText` puts between adjacent texts are
  removed; attributes the page has and the component does not render are
  left as they are. The component starts from its `initialState`, so a
  page rendered from a state its `Initialize` changed is first rendered
  back to that state and then forward by the client's own initializer.
  `runUI` is unchanged.
- `Halogen.Static.embed ident json` writes a
  `<script type="application/json">` with that id holding the JSON text,
  every `<` in it written `\u003c` so that nothing in the text can end the
  script, and `Halogen.IO.Util.readEmbedded ident` reads the text of the
  element with that id back in the browser. With them a server can put the
  state it rendered a page in beside the page, for the component's
  `initialState`, which runs in its monad, to start from instead of taking
  the page back to its own first state. The format of the text is the
  application's.
- `Halogen.VDom.DOM.hydrateVDom` is `buildVDom` adopting a tree that is
  already there, from a node to start at; the machine it returns patches
  like any other. `VDomSpec` has a new field, `hydrateWidget`, its widgets'
  counterpart: a spec built by hand adds
  `hydrateWidget = \spec _ -> spec.buildWidget spec` for widgets that are
  never adopted, or `Halogen.VDom.Thunk.hydrateThunk` for thunks.
- `MonadDOM` can read the tree it builds, which adopting a prerendered
  page takes: `firstChild`, `nodeKind` (an element with its namespace and
  local name, a text with its text, a comment, or something else, as the
  new `DomNodeKind`) and `nodeToElement` are new methods, and
  `nextSibling` moved to `MonadDOM` from `MonadBrowserDOM`. All four have
  lifted defaults, like the other methods, so an instance for a
  transformer needs nothing new; a backend of one's own defines them, and
  one that is never hydrated, as Pixi's is not, can answer that a node has
  no children and is not an element, which makes hydrating build afresh.
  Code that called `nextSibling` under a `MonadBrowserDOM` constraint is
  unchanged, since `MonadDOM` is its superclass; an instance that defined
  it in `MonadBrowserDOM` defines it in `MonadDOM` instead, and an import
  list naming it under `MonadBrowserDOM` names it under `MonadDOM`.

- `Interaction` has a `fit` field: the size of a world rectangle that the
  camera at zoom 1 shows whole, centred on its focus, on whatever surface
  the renderer has, so a board of a fixed size fills a canvas the
  application never measures, and `zoom` and `zoomRange` count from "all of
  it in view". `Nothing`, the default, keeps zoom 1 at one world unit per
  pixel. `fitScale` is the factor a renderer multiplies the zoom by. Code
  that builds an `Interaction` with all its fields adds `fit = Nothing`.
- **Fix:** a program's worker (the thread running a `lift`/`liftIO`) no
  longer runs the tree's loop. A `liftIO` that notified a subscribed
  emitter, or called the socket's `query` or `dispose`, ran the handler on
  the worker itself when the loop was idle; if that handler killed the fork
  (or removed the component) the kill landed in the handler, which died with
  `AsyncCancelled` half way. Such work is now queued for the loop, as a
  callback from another thread is.
- `runUI` (both drivers), `MonadUI` and `Halogen.Portal` ask only for
  `MonadBrowserDOM m` and `MonadUnliftIO m`: the `MonadFork`, `MonadKill`,
  `MonadParallel`, `MonadMask` and `MonadUUID` constraints were left over
  from the driver before the loop and nothing used them. An application
  monad no longer has to derive them (the classes and the `BrowserDOM` and
  `MemDOM` instances remain). `Halogen.Subscription.create` tells
  subscribers apart by a counter instead of a UUID, so it needs only
  `MonadIO`. `mapAction`, `hoist`, `runDelayedStateT` and
  `Halogen.HTML.Layout.end` lost constraints they did not use.
- Every numeric SVG attribute (`x`, `width`, `r`, `strokeWidth`, `viewBox`,
  `transform`'s numbers, …) is written with `svgNumber`, as path commands
  and `points` already were: `1` where it was `1.0`. Code comparing the
  rendered attribute text sees the change.
- The browser `MonadDOM` instances are one module for both browser
  backends, `Halogen.VDom.DOM.Monad.JSFFI`, its bindings declared once
  through `browserJS`; `Halogen.VDom.DOM.Monad.JS` and `.WASM` are gone.
  `Halogen.JSBits.mkSyncCallback` is now what a DOM listener is on both
  backends (a sync export on wasm, which runs until it waits).
- Natively `Data.Foreign.readProp` finds nothing instead of panicking.
- `Halogen.join` on a fork that was killed cancels the joining program
  (purescript-halogen throws an error there); the haddock says so, and so
  does this entry, since a program cannot `catch` it.
- The warning set grew by `-Wredundant-constraints` and `-Wunused-packages`,
  in this and every other package of the repository; `async` and
  `unordered-containers` were dependencies nothing used.

SVG: `SE.animateTransform` and `SE.set` (their rows `SVGanimateTransform`
and `SVGset`, so `SA.fillAnim` types on them); `SE.mask` takes its own row,
`SVGmask`, whose field `maskContentsUnits` is now spelled
`maskContentUnits`, as `SA.maskContentUnits` wants; `SVGuse` and `SVGimage`
take `xlinkHref`. Every SVG element takes focus, touch and `onTransitionEnd`
handlers, `<svg>` and `<image>` `onLoad` and `onError`; `<path>`,
`<circle>`, `<ellipse>`, `<line>` and `<rect>` take `pathLength`.
`<marker>` takes `viewBox` and `preserveAspectRatio` (and lost the
`strokeWidth` it had twice, which made every typed attribute on it fail);
`<svg>`, `<polygon>`, `<polyline>`, `<image>` and `<foreignObject>` take
`transform`; the animations take `href` and `xlinkHref`; `<mpath>` takes the
global attributes and `href`. The basic shapes (`<rect>`, `<circle>`,
`<ellipse>`, `<line>`, `<polyline>`, `<polygon>`, `<path>`) take every
presentation attribute, as `<g>` does. `SA.xlinkHref` puts the attribute in
the XLink namespace (`http://www.w3.org/1999/xlink`), not one named `xlink`.

The browser bindings (`Web.Event.Event`, `Web.HTML.Window`,
`Web.HTML.HTMLDocument`, `Control.Monad.UUID`) are declared once, without CPP,
through `Halogen.JSBits.browserJS`; core depends on `haskell-halogen-jsbits` on
every architecture. Natively `Foreign` is `Halogen.JSBits.JSVal` and an
`EventListener` holds a `Halogen.JSBits.Callback`. Two native stubs changed:
`currentTarget` returns `Nothing` and `innerWidth`/`innerHeight` return 0,
where they panicked.

`onPointerDown`, `onPointerMove`, `onPointerUp` and the other pointer event
handlers, and pointer and drag and drop events on SVG elements, which only
accepted mouse and keyboard ones.

`currentTarget` now consistently returns the node running the handler on both
browser backends, including when an event bubbles from a descendant. Legacy DOM
tracing instrumentation and its Cabal flag have been removed.

- `Halogen.Canvas.Properties.cacheAsTexture` (`CacheAsTexture`): a group
  drawn once into a texture, at a given resolution, and shown as that
  texture until something inside it changes. Backends without such a thing
  may ignore it.
- SVG path commands (`Halogen.Svg.Attributes`, and so canvas paths) and
  `points` write their numbers with `svgNumber`, not `show`: to a thousandth,
  with no exponent and no trailing zeros (`M1, 2.5`, where it was
  `M1.0, 2.5`). `show` on a `Double` is slow, slowest in WebAssembly, and a
  scene of paths can hold tens of thousands of numbers: in a WebAssembly
  game, the first render of a board with fog of war (every hex's cloud a
  path) went from about 10 s to under 5 under an 8× slowed CPU. NaN, the
  infinities and numbers from 1e15 up are still written by `show`.
- `HitArea` has `PolygonHit`, a polygon given by its corners: a tile the
  shape of a hex is hit to its edges, where a circle left gaps between tiles.
- Canvas scenes have `Halogen.Canvas.Elements.memoized` and `lazy`, as HTML
  has: while the value a part of a scene is rendered from stays equal, a
  render skips building and diffing the part and updating its props. A
  scene's widget type is now that thunk (`Thunk (CanvasNode event) i`)
  instead of `Void`; code that matched on `unCanvasNode`'s type names it.
- Fix: mapping the actions of a memoized part (`fmap` on HTML or a canvas
  node holding it, or `hoist`) is part of the part's identity. A part whose
  input stayed equal kept the handlers built under the old mapping, and
  went on sending the old actions. Mappings are compared by reference, so a
  memoized part mapped by a function built anew in each render is built
  again in each render. **Breaking:** `Thunk` has a field for the mappings;
  build one with `Halogen.VDom.Thunk.mkThunk`, and map it with `mapThunk`,
  or `mapThunkBy` to name the mapping by something stabler than the
  function.
- **Breaking: `lift` and `liftIO` in `HalogenM` now suspend the program.** A
  tree's components run on one loop per tree
  (`Halogen.IO.Driver.Runtime`), as purescript-halogen's run on `Aff`: the
  synchronous parts of a program run there one piece at a time, and `lift`
  / `liftIO` is where a program waits, as `liftAff` is. The action runs on
  a worker thread while the rest of the tree goes on, and the program
  resumes through the loop afterwards. Anything that must happen at once
  (`preventDefault`, `stopPropagation`, focusing an element, reading the
  DOM as it is now, `localStorage`, handing a scene to a canvas in order)
  has to move to the new `Halogen.liftEffect` (hooks: `Hooks.liftEffect`),
  which runs synchronously on the loop and must not wait. Code that used
  `liftIO` for these still compiles, but now runs after the event handler
  has returned to the browser, too late to cancel anything.
- A program stops the moment it is cancelled: killed (by `kill`, its own
  fork's included), or its component removed, also by the program's own
  synchronous work. Nothing after that point runs, not even an error
  handler. A cancelled program's `lift` worker is killed.
- Parallel branches (`parallel`/`sequential` in `HalogenM`) are cancelled
  with the program they belong to, each with its own worker; the first
  branch to fail cancels the others, and one not started yet never starts.
- An event a component dispatches from `liftEffect` (`element.click()`,
  `dispatchEvent`) is handled before the dispatch returns, as in the
  browser, so its handler can still cancel it or stop its propagation.
  On the wasm backend DOM event listeners are sync exports (`"wrapper
  sync"`), which is what re-entering Haskell from a synchronous JavaScript
  call needs; a listener runs until it ends or waits, and the rest of it
  runs after it has returned, as on the JavaScript backend.
- A render pass that fails commits nothing and takes back the children it
  made, whatever fails before its commit. In the DOM backend, what a
  failed patch of a component left is taken off the page at once, an empty
  text node holding its place (which the parent moves and removes as it
  would the component's root), and the next render builds the HTML afresh
  there, instead of diffing against a record the failed patch made untrue.
- `HalogenM` has `MonadThrow` and `MonadCatch` instances; a failure after a
  suspension reaches the handler too.
- `runUI` returns once the tree's components are initialized, and a state
  change waits for the initializers of the children its render created,
  as in purescript-halogen.

- On the JavaScript backend, core defines the few functions other libraries
  import that GHC's JavaScript runtime lacks: `splitmix_init` from splitmix,
  and `readlink`, `geteuid`, `getpwuid_r` and `sysconf` from unix (hspec
  reaches all of them, through QuickCheck and directory), and `realloc`. A
  program that links core, a test suite included, no longer needs its own
  copies. They work in a page as well as under Node, and each is defined only
  if nothing else defines it, so a library that later ships its own keeps it.
  The `js-polyfills` flag (on by default) leaves them out when turned off.
  POLYFILLS.md in the repository says where each belongs upstream.
- A property that stops being rendered is cleared from the element. It used to
  be deleted, which does nothing to a DOM property: those are accessors on the
  element's prototype, not properties of the element itself, so a `title` or
  `disabled` rendered once stayed on the element after its prop was gone. It is
  now set back as purescript-halogen-vdom does: to `""` if it holds a string,
  to `1` for `rowSpan` and `colSpan`, and to `undefined` otherwise.
- `Halogen.newRefLabel` makes a ref label from a name and a fresh UUID, for a
  component to generate in `initialState` and keep in its state. A fixed label
  can collide: refs are looked up in the component that rendered them, and a
  component that renders HTML handed to it by its parent (a tab bar, a list)
  registers that HTML's refs among its own. `Halogen.Canvas` uses it.
- A component's refs are recorded as soon as their elements are created or
  removed, rather than queued with its actions. Queued handlers are forked,
  and a forked thread starts only when the scheduler gets to it, while
  initialisers run straight away, so an initialiser that looked up one of its
  own refs could run first and find nothing. Material's components look up
  their root element that way, and failed with "no HTMLElement found" when
  mounted after another component had just been disposed. purescript-halogen
  gets this order from Aff's `fork`, which starts a fiber at once.
- A patch writes a property only when its rendered value has changed, as
  purescript-halogen-vdom does. Old and new values were compared by pointer, and
  a render builds every value afresh, so each patch wrote every property back
  and undid whatever the page had changed in between: a JavaScript widget's
  classes (Material's notched outline lost its notch this way), or a checkbox
  the user had ticked while its rendered `checked` stayed the same. `value` is
  still compared against the element on every patch, so an input whose
  component turns an edit down gets its value put back. `PropScalar` and
  `propScalar`, the comparison both use, moved from
  `Halogen.VDom.DOM.Monad.Native` to `Halogen.VDom.DOM.Monad.Class`; the native
  module still exports `PropScalar`.
- `Halogen.HTML.Properties.hidden` sets the `hidden` property, as it does in
  purescript-halogen.
- The browser's own storage. `MonadBrowserDOM` gains `readStorageItem`,
  `writeStorageItem`, `removeStorageItem` and `storageItemKeys`, which read and
  write one key of a store at a time as text, and `Web.Storage.Storage` says
  what that text is: the base64 of whatever `Web.Storage.Serialize` turned a
  value into, kept under a key prefixed to say it is this program's. That class
  writes as JSON by default, so a type with `ToJSON` and `FromJSON` needs only
  an empty instance. One entry per key rather than one object holding every
  key, because a store is shared by every tab open on the page and an object
  would have to be read, changed and written back -- which loses whatever
  another tab wrote in between. The in-memory DOM has the two stores as well,
  kept in a global `IORef`, so what a page persists can be tested without a
  browser.
- `Web.HTML.Window` for the viewport size and the URL's fragment, and
  `Web.HTML.Cookie` for cookies one at a time — the parsing and rendering of
  the cookie string are pure, and percent-encode what a cookie cannot carry.
  `locationHash` together with a `hashchange` listener is enough to route a
  single-page app served from static files, back button included.
- `Halogen.Subscription.lowerEmitter` runs an emitter's registration in `IO`,
  which is what the driver subscribes in. `Halogen.Query.Event.eventListener`
  builds an emitter in the component's monad, so until now the two could not
  be put together.
- `Web.Event.Event` gains `preventDefault`, `stopPropagation` and
  `stopImmediatePropagation`, and every event newtype gains `toEvent`. Off the
  browser backends the three are no-ops rather than a `panic`, so a handler
  written for the browser can still be run against the in-memory DOM.
- JavaScript event callbacks start synchronously, so cancellation takes effect
  during dispatch. A callback that blocks continues asynchronously.
- **Fix.** A forked program is registered as running for as long as it runs.
  The bookkeeping that strikes a fork off the register was being run *before*
  the program instead of after it, which left `kill` and `join` with nothing to
  find — both were silently no-ops — and let a component's forks carry on after
  the component was finalized.

## 0.10.0 - 2026-09-14

- **Breaking.** `MonadDOM` no longer has an instance at `IO`. Each backend is
  its own newtype over `IO` — `BrowserDOM` for the browser, `MemDOM` for the
  in-memory document, `PixiDOM` in `haskell-halogen-pixi` — so more than one
  can exist in a single build, and a backend can say what its tree is made of.
  Applications that ran the driver directly should wrap the call:
  `runBrowserDOM HA.awaitBody >>= runUI component ()`.
- **Breaking.** The node types are associated type families on `MonadDOM`
  (`DomNode`, `DomElement`, `DomDocument`, `DomEventListener`,
  `DomEventTarget`), which is what lets a non-browser tree be a `MonadDOM` at
  all. The browser-specific operations — document splicing and the window
  globals — moved to `MonadBrowserDOM`, which carries the equalities back to
  the concrete `Node`, `Element` and friends as superclasses. Named attributes
  and properties are `MonadAttributes`, which only an HTML backend implements.
- **Breaking.** `MonadDOM` has `PrimMonad` as a superclass instead of its own
  mutable-cell operations; a `MutVar (PrimState m)` replaces the previous
  associated `Ref`. `log` was dropped.
- **Breaking.** The component monad is the DOM monad. `MonadDOM`,
  `MonadAttributes` and `MonadBrowserDOM` lift through transformers — the
  methods have defaults, and instances for `ReaderT` and `IdentityT` come with
  them — so an application monad is a stack over a backend and derives them:
  @newtype AppM a = AppM (ReaderT Config BrowserDOM a) deriving newtype
  (..., MonadBrowserDOM)@. `StateT` and friends are deliberately absent: a
  listener is called back by the DOM, so `mkEventListener` has to run the
  transformer, and a state update made inside a callback has nowhere to go.
  `runUI` therefore takes no natural transformations, and `runUIWith` is gone.
  `VDomSpec` lost its `dom` parameter and its `runDom` field; `buildProp`
  takes only the handler and the element.
- Add `Halogen.Canvas.Types`, `.Core`, `.Elements` and `.Properties`: a
  declarative scene language in the shape of `Halogen.HTML`, backend-neutral,
  and reconciled by `Halogen.VDom.DOM.buildVDom` like any other `VDom`. Shapes
  include an SVG `Path`, sharing the path commands in `Halogen.Svg.Attributes`.
  The cursor is an enumeration of the CSS keywords rather than free text: a
  misspelled keyword is silently ignored by the browser, which is the worst
  way to find out.
- Add `Clay.Extra.Pointer` with `touch-action`, which Clay does not cover.
  `Halogen.Canvas` styles its host element with Clay rather than a CSS string.
- Add `Halogen.Canvas`: a renderer-agnostic component that owns a canvas DOM
  node and delegates mounting, updating and teardown to a `Renderer` record.
  `haskell-halogen-pixi` implements that interface for PixiJS v8.
- Fix duplicate keys in `Halogen.VDom.Utils`. Two props with the same key, or
  two keyed children under the same key, each applied their effect while only
  one was recorded — and the build path recorded the first while the patch
  path recorded the last, so the second patch compared against the wrong one
  and settled on the losing value. Shadowed entries are now dropped before any
  effect runs, so the last one wins throughout. This affects HTML as much as
  the canvas.
- Re-export `~` from `HPrelude` via `Data.Type.Equality`.
- Move into the `haskell-halogen` monorepo alongside `haskell-halogen-material`
  and `haskell-halogen-pixi`. The library now lives in `core/`; the example app
  moved to `examples/vanilla`.

## 0.9.0 - 2025-05-30

- Update `clay`
- Insert `base` and `clay` version bounds
- Release version

## 0.8.0 - 2025-02-04

- Add `Halogen.Portal` for teleporting children across DOM elements (i.e. to body)
- Revert adding input to `Slot` type
- Add Java Swing - inspired CSS layout managers 

## 0.7.0 -- 2025-01-18

Remove dependency on `clock` which doesn't build on darwin

## 0.6.1 -- 2025-01-16

Fix `foreignToBool`

## 0.6.0 -- 2025-01-16

- Add `Halogen.Svg` modules
- Use `RequiredTypeArguments` for slot proxies

## 0.5.1 -- 2025-01-15

Fix `for` HTML property.

## 0.5.0 -- 2025-01-15

Allow monadic `initialState` function.

## 0.4.0 -- 2025-01-10

Fix unnecessary DOM replaces in foreign code

## 0.3.2 -- 2025-01-10

Add `-fexpose-all-unfoldings` to JS build and export `label` and `p` mistakenly hidden from `Halogen.HTML`

## 0.3.1 -- 2025-01-09

Use `isTrue#` for `reallyUnsafePtrEquality#`

## 0.3.0 -- 2025-01-08

Fix bugs related to style and class rendering, add IO specialisation, add `input` type to `H.Slot` to avoid `unsafeCoerce`.

## 0.2.0 -- 2024-12-28

More complete release, with events, properties and Clay integration

## 0.1.0 -- 2024-12-21

* First version. Released on an unsuspecting world.
