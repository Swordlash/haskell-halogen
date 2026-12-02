{-# LANGUAGE CPP #-}

-- | Tests for the VDom build/patch/halt machinery, run against the in-memory
-- DOM in "Halogen.VDom.DOM.Monad.Native".
--
-- These are the first tests to drive 'buildVDom' and 'step' directly. Before
-- the native backend existed there was nowhere to run them: the only 'MonadDOM'
-- instances needed a browser, and the driver-level test deliberately supplies
-- its own DOM-free 'RenderSpec'.
--
-- The properties worth holding onto are about /identity/, not just output —
-- patching is supposed to mutate the nodes already in the tree rather than
-- rebuild them, and that is exactly what a serialised snapshot cannot see.
module Test.NativeDom (spec) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))

import Test.Hspec (Spec, xdescribe)

spec :: Spec
spec = xdescribe "native VDom" $ pure ()

#else

import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import Halogen.VDom.DOM (VDomSpec (..), buildVDom)
import Halogen.VDom.DOM.Monad (MemDOM (..), appendChild, propertyEquals, runMemDOM, setProperty, setTextContent)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Halogen.VDom.DOM.Prop (EventMatch (..), HandlerOptions (..), KeyMatch (..), Prop (..), PropValue (..), buildProp, handlerOptions, keyMatch)
import Halogen.VDom.Machine (Step, extract)
import Halogen.VDom.Machine qualified as M
import Halogen.VDom.Types (ElemName (..), Namespace (..), VDom (..))
import Test.Hspec (Spec, describe, it)
import Test.Utils (assertEqual, assertWith)
import Web.DOM.Internal.Types (Document, Element, Node)
import Web.Event.Event (EventType (..))
import Web.UIEvent.KeyboardEvent qualified as KE
import Web.HTML.Common (AttrName (..))

-- | The tests never build widgets, so the widget type is uninhabited.
type TestVDom = VDom [Prop Text] Void

type TestStep = Step MemDOM TestVDom Node

-- | A spec over a fresh document, plus the sink that collects whatever the
-- handlers emit.
newSpec :: IO (VDomSpec MemDOM [Prop Text] Void, IORef [Text])
newSpec = do
  doc <- N.newDocument
  emitted <- newIORef []
  let vspec =
        VDomSpec
          { buildWidget = \_ -> absurd
          , hydrateWidget = \_ _ -> absurd
          , buildAttributes = buildProp (\msg -> liftIO (modifyIORef' emitted (<> [msg])))
          , document = N.fromNative doc :: Document
          }
  pure (vspec, emitted)

-- The machinery runs in MemDOM; the assertions are ordinary IO, so each of
-- the three machine operations is unwrapped once here rather than at every
-- call in the spec below.
build :: VDomSpec MemDOM [Prop Text] Void -> TestVDom -> IO TestStep
build vspec = runMemDOM . buildVDom vspec

step :: TestStep -> TestVDom -> IO TestStep
step s = runMemDOM . M.step s

halt :: TestStep -> IO ()
halt = runMemDOM . M.halt

-- | The rendered node of a step, as HTML.
snapshot :: TestStep -> IO Text
snapshot = N.renderToText . N.toNative . extract

-- | Serialising the step fails, as it must for a tree HTML cannot write.
refused :: TestStep -> IO ()
refused s = do
  result <- try (snapshot s)
  assertWith "serialising it is refused" (either (\(_ :: SomeException) -> True) (const False) result)

-- | Run the rendered element's listeners for a type, as the browser would
-- for an event with these properties.
fire :: TestStep -> Text -> Aeson.Value -> IO ()
fire s ty properties = do
  listeners <- readIORef (N.toNative (extract s)).listeners
  for_ [l | l <- listeners, l.eventType == ty] $ \l -> runMemDOM (l.fire (N.event properties))

-- | The rendered element's listeners, by identity.
listenerIdents :: TestStep -> IO [Int]
listenerIdents s = map (.ident) <$> readIORef (N.toNative (extract s)).listeners

-- | The identity of the rendered node. Stable across a patch exactly when the
-- machinery reused the node instead of replacing it.
identOf :: TestStep -> Int
identOf s = (N.toNative (extract s)).ident

childIdents :: TestStep -> IO [Int]
childIdents s = map (.ident) <$> N.childNodes (N.toNative (extract s))

el :: Text -> [Prop Text] -> [TestVDom] -> TestVDom
el name props = Elem Nothing (ElemName name) props

keyed :: Text -> [(Text, TestVDom)] -> TestVDom
keyed name = Keyed Nothing (ElemName name) []

attr :: Text -> Text -> Prop Text
attr name = Attribute Nothing (AttrName name)

item :: Text -> TestVDom
item t = el "li" [] [Text t]

spec :: Spec
spec = describe "native VDom" $ do
  describe "building" $ do
    it "renders nested elements and text" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [attr "class" "box"] [el "p" [] [Text "hello"], Text "!"]
      assertEqual "markup"
        "<div class=\"box\"><p>hello</p>!</div>"
        =<< snapshot s

    it "escapes text and attribute values" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [attr "title" "a\"b&c"] [Text "1 < 2 & 3 > 2"]
      assertEqual "markup"
        "<div title=\"a&quot;b&amp;c\">1 &lt; 2 &amp; 3 &gt; 2</div>"
        =<< snapshot s

    it "keeps Unicode runs around escapes across output chunks" $ do
      (vspec, _) <- newSpec
      let run = T.replicate 20000 "ż😀"
          value = run <> "<&\"\r\xa0" <> run
      s <- build vspec $ el "p" [attr "title" value] [Text value]
      assertEqual "markup"
        ("<p title=\"" <> run <> "&lt;&amp;&quot;&#13;&nbsp;" <> run <> "\">" <> run <> "&lt;&amp;\"&#13;&nbsp;" <> run <> "</p>")
        =<< snapshot s

    it "omits the closing tag for void elements" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [] [el "br" [] [], el "img" [attr "src" "x.png"] []]
      assertEqual "markup" "<div><br><img src=\"x.png\"></div>" =<< snapshot s

  describe "serialising" $ do
    it "writes a renamed property under its attribute's name" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "label" [Property "className" (TxtProp "a b"), Property "htmlFor" (TxtProp "box"), Property "tabIndex" (IntProp (2 :: Int))] []
      assertEqual "markup" "<label class=\"a b\" for=\"box\" tabindex=\"2\"></label>" =<< snapshot s

    it "writes a boolean property as an attribute's presence" $ do
      (vspec, _) <- newSpec
      s <-
        build vspec
          $ el
            "div"
            []
            [ el "input" [Property "checked" (BoolProp True), Property "disabled" (BoolProp False), Property "readOnly" (BoolProp True)] []
            , el "p" [Property "hidden" (BoolProp True)] []
            , el "p" [Property "hidden" (BoolProp False)] []
            ]
      assertEqual "markup" "<div><input checked readonly><p hidden></p><p></p></div>" =<< snapshot s

    it "spells an enumerated property as its attribute does" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "p" [Property "draggable" (BoolProp True), Property "spellcheck" (BoolProp False), Property "translate" (BoolProp False)] []
      assertEqual "markup" "<p draggable=\"true\" spellcheck=\"false\" translate=\"no\"></p>" =<< snapshot s

    it "writes numbers as JavaScript does" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "input" [Property "min" (NumProp 1), Property "max" (NumProp 2.5), Property "step" (NumProp 0.01)] []
      assertEqual "markup" "<input max=\"2.5\" min=\"1\" step=\"0.01\">" =<< snapshot s

    it "leaves out a property HTML has no attribute for" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "select" [Property "selectedIndex" (IntProp (1 :: Int)), Property "indeterminate" (BoolProp True)] []
      assertEqual "markup" "<select></select>" =<< snapshot s

    it "lets a property win over an attribute of the same name" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "input" [attr "value" "default", Property "value" (TxtProp "current"), attr "disabled" "", Property "disabled" (BoolProp False)] []
      assertEqual "markup" "<input value=\"current\">" =<< snapshot s

    it "writes a textarea's value as its text" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "textarea" [Property "value" (TxtProp "a < b")] [Text "ignored"]
      assertEqual "markup" "<textarea>a &lt; b</textarea>" =<< snapshot s

    it "marks the option a select's value picks, and only the first" $ do
      (vspec, _) <- newSpec
      s <-
        build vspec
          $ el
            "select"
            [Property "value" (TxtProp "b")]
            [ el "option" [Property "selected" (BoolProp True)] [Text "a"]
            , el "optgroup" [] [el "option" [attr "value" "b"] [Text "Bee"]]
            , el "option" [] [Text " b "]
            ]
      assertEqual "markup"
        "<select><option>a</option><optgroup><option selected value=\"b\">Bee</option></optgroup><option> b </option></select>"
        =<< snapshot s

    it "writes no xmlns for an svg root, whose tag says its namespace" $ do
      (vspec, _) <- newSpec
      let svg name = Elem (Just (Namespace "http://www.w3.org/2000/svg")) (ElemName name)
      s <- build vspec $ el "div" [] [svg "svg" [attr "viewBox" "0 0 1 1"] [svg "circle" [attr "r" "1"] []]]
      assertEqual "markup"
        "<div><svg viewBox=\"0 0 1 1\"><circle r=\"1\"></circle></svg></div>"
        =<< snapshot s

    it "prefixes an attribute in the XLink namespace" $ do
      (vspec, _) <- newSpec
      let xlink = Attribute (Just (Namespace "http://www.w3.org/1999/xlink")) . AttrName
          svgNs = Just (Namespace "http://www.w3.org/2000/svg")
      s <- build vspec $ Elem svgNs (ElemName "svg") [] [Elem svgNs (ElemName "use") [xlink "xlink:href" "#a", xlink "title" "t"] []]
      assertEqual "markup"
        "<svg><use xlink:title=\"t\" xlink:href=\"#a\"></use></svg>"
        =<< snapshot s

    it "separates adjacent text nodes with an empty comment" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "p" [] [Text "a", Text "b", el "br" [] [], Text "c", Text "", Text "d"]
      assertEqual "markup" "<p>a<!---->b<br>c<!----><!---->d</p>" =<< snapshot s

    it "leaves the text of a style or script unescaped" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [] [el "style" [] [Text "a > b { content: \"&\" }"], el "script" [] [Text "x = '&amp;' && 1 < 2"]]
      assertEqual "markup"
        "<div><style>a > b { content: \"&\" }</style><script>x = '&amp;' && 1 < 2</script></div>"
        =<< snapshot s

    it "escapes angle brackets and non-breaking spaces in attributes" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "p" [attr "title" "<a>\xa0"] [Text "x\xa0y"]
      assertEqual "markup" "<p title=\"&lt;a&gt;&nbsp;\">x&nbsp;y</p>" =<< snapshot s

    it "writes a carriage return as a character reference" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "p" [attr "title" "a\r\nb"] [Text "c\rd"]
      assertEqual "markup" "<p title=\"a&#13;\nb\">c&#13;d</p>" =<< snapshot s

    it "separates adjacent text nodes everywhere but in raw text" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [] [el "script" [] [Text "let a = 1;", Text "let b = 2;"], el "div" [] [Text "a", Text "b"]]
      assertEqual "markup" "<div><script>let a = 1;let b = 2;</script><div>a<!---->b</div></div>" =<< snapshot s

    it "matches an option's text by collapsing ASCII white space only" $ do
      (vspec, _) <- newSpec
      let select value = el "select" [Property "value" (TxtProp value)] [el "option" [] [Text " a\xa0\&b "]]
      plain <- build vspec (select "a b")
      assertEqual "a plain space is not a non-breaking one" "<select><option> a&nbsp;b </option></select>" =<< snapshot plain
      nbsp <- build vspec (select "a\xa0\&b")
      assertEqual "the non-breaking space is part of the value" "<select><option selected> a&nbsp;b </option></select>" =<< snapshot nbsp

    it "writes numbers as JavaScript's Number::toString does" $ do
      (vspec, _) <- newSpec
      let spelled x = do
            s <- build vspec $ el "input" [Property "step" (NumProp x)] []
            snapshot s
      for_
        [ (1e-7, "1e-7")
        , (1e21, "1e+21")
        , (5e-324, "5e-324")
        , (0.000001, "0.000001")
        , (123456789012345680000, "123456789012345680000")
        , (0.1, "0.1")
        , (100, "100")
        , (1.5, "1.5")
        , (1e100, "1e+100")
        , (-1.5e-9, "-1.5e-9")
        , (-0, "0")
        ]
        $ \(x, expected) -> assertEqual (show x) ("<input step=\"" <> expected <> "\">") =<< spelled x

    it "refuses a plaintext element, which HTML cannot end" $ do
      (vspec, _) <- newSpec
      refused =<< build vspec (el "div" [] [el "plaintext" [] [Text "x"]])

    it "refuses a raw-text element whose text holds its own end tag" $ do
      (vspec, _) <- newSpec
      refused =<< build vspec (el "script" [] [Text "x</script/.test(y)"])
      refused =<< build vspec (el "style" [] [Text "a { } </STYLE >"])
      refused =<< build vspec (el "xmp" [] [Text "a </xmp> b"])

    it "writes a raw-text element's text as it is when no end tag is in it" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "script" [] [Text "'</scripts' + '</scriptx'"]
      assertEqual "markup" "<script>'</scripts' + '</scriptx'</script>" =<< snapshot s

    it "refuses U+0000 in text, in an attribute and in raw text" $ do
      (vspec, _) <- newSpec
      refused =<< build vspec (el "p" [] [Text "a\0b"])
      refused =<< build vspec (el "p" [attr "title" "a\0b"] [])
      refused =<< build vspec (el "script" [] [Text "a\0b"])

    it "writes foreign elements where the parser would make them, and refuses them elsewhere" $ do
      (vspec, _) <- newSpec
      let svg name = Elem (Just (Namespace "http://www.w3.org/2000/svg")) (ElemName name)
      inside <- build vspec $ el "div" [] [svg "svg" [] [svg "circle" [] []]]
      assertEqual "an svg holding a circle" "<div><svg><circle></circle></svg></div>" =<< snapshot inside
      refused =<< build vspec (el "div" [] [svg "circle" [] []])
      integrated <- build vspec $ svg "svg" [] [svg "foreignObject" [] [el "div" [] []]]
      assertEqual "HTML in a foreignObject" "<svg><foreignObject><div></div></foreignObject></svg>" =<< snapshot integrated
      refused =<< build vspec (svg "svg" [] [el "div" [] []])

    it "omits the end tag of every void element, param included" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "object" [] [el "param" [attr "name" "a"] []]
      assertEqual "markup" "<object><param name=\"a\"></object>" =<< snapshot s

    it "refuses an element in a namespace HTML cannot put one in" $ do
      (vspec, _) <- newSpec
      refused =<< build vspec (Elem (Just (Namespace "urn:example")) (ElemName "widget") [] [])

    it "keeps a newline that starts a pre" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "pre" [] [Text "\nindented"]
      assertEqual "markup" "<pre>\n\nindented</pre>" =<< snapshot s

    it "keeps a newline that starts a textarea's value" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "textarea" [Property "value" (TxtProp "\n<&")] []
      assertEqual "markup" "<textarea>\n\n&lt;&amp;</textarea>" =<< snapshot s

    it "does not double a pre's newline after an adjacent-text separator" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "pre" [] [Text "", Text "\nindented"]
      assertEqual "markup" "<pre><!---->\nindented</pre>" =<< snapshot s

    it "empties an element whose text content is set, as the DOM does" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [] [el "p" [] [Text "prerendered"]]
      runMemDOM $ setTextContent "" (extract s)
      assertEqual "emptied" "<div></div>" =<< snapshot s
      runMemDOM $ setTextContent "replaced" (extract s)
      assertEqual "replaced" "<div>replaced</div>" =<< snapshot s

  describe "patching" $ do
    it "mutates the existing node when the tag is unchanged" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "div" [attr "class" "before"] [Text "one"]
      s1 <- step s0 $ el "div" [attr "class" "after"] [Text "two"]
      assertEqual "node is reused" (identOf s0) (identOf s1)
      assertEqual "markup" "<div class=\"after\">two</div>" =<< snapshot s1

    it "replaces the node when the tag changes" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "div" [] [Text "x"]
      s1 <- step s0 $ el "span" [] [Text "x"]
      assertWith "node is not reused" (identOf s0 /= identOf s1)
      assertEqual "markup" "<span>x</span>" =<< snapshot s1

    it "removes attributes that are gone from the new vdom" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "div" [attr "id" "a", attr "title" "t"] []
      s1 <- step s0 $ el "div" [attr "id" "a"] []
      assertEqual "markup" "<div id=\"a\"></div>" =<< snapshot s1

    it "updates a text node in place" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ Text "before"
      s1 <- step s0 $ Text "after"
      assertEqual "node is reused" (identOf s0) (identOf s1)
      assertEqual "markup" "after" =<< snapshot s1

    it "grows and shrinks unkeyed children" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "ul" [] [el "li" [] [Text "a"]]
      s1 <- step s0 $ el "ul" [] [el "li" [] [Text "a"], el "li" [] [Text "b"]]
      assertEqual "grown" "<ul><li>a</li><li>b</li></ul>" =<< snapshot s1
      s2 <- step s1 $ el "ul" [] [el "li" [] [Text "z"]]
      assertEqual "shrunk" "<ul><li>z</li></ul>" =<< snapshot s2

  describe "properties" $ do
    it "sets properties on the element, and writes them into markup as attributes" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "input" [Property "value" (TxtProp "typed")] []
      assertEqual "markup" "<input value=\"typed\">" =<< snapshot s
      assertEqual "property is set" [("value", "typed")]
        =<< N.propertyList (N.toNative (extract s))

    it "updates and prunes properties across a patch" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "input" [Property "value" (TxtProp "one"), Property "tabindex" (IntProp (1 :: Int))] []
      assertEqual "initial" [("tabindex", "1"), ("value", "one")]
        =<< N.propertyList (N.toNative (extract s0))
      s1 <- step s0 $ el "input" [Property "value" (TxtProp "two")] []
      assertEqual "updated and pruned" [("value", "two")]
        =<< N.propertyList (N.toNative (extract s1))

    -- Something other than the reconciler -- a JavaScript widget adding a
    -- class, the user ticking a box -- may change a property between patches.
    -- A patch that renders the same value must leave that change alone, as
    -- purescript-halogen-vdom does; comparing the rendered values by pointer
    -- found every freshly built one different and wrote them all back.
    it "leaves a property alone while its rendered value is unchanged" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "div" [Property "className" (TxtProp "a")] []
      let element = N.fromNative (N.toNative (extract s0)) :: Element
      runMemDOM $ setProperty "className" (TxtProp "a widget-added") element
      s1 <- step s0 $ el "div" [Property "className" (TxtProp ("" <> "a"))] []
      assertEqual "the page's change survives" [("className", "a widget-added")]
        =<< N.propertyList (N.toNative (extract s1))
      s2 <- step s1 $ el "div" [Property "className" (TxtProp "b")] []
      assertEqual "a changed value is written" [("className", "b")]
        =<< N.propertyList (N.toNative (extract s2))

    -- value too, which the reader edits: a render of a state that has not
    -- seen the edit yet must not write the old text over it. The price is
    -- that an edit the component turns down while rendering the same value
    -- stays (see "Test.TypedValue").
    it "leaves what the reader typed while the rendered value is unchanged, an edit turned down included" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "input" [Property "value" (TxtProp "kept")] []
      let element = N.fromNative (N.toNative (extract s0)) :: Element
      runMemDOM $ setProperty "value" (TxtProp "typed") element
      s1 <- step s0 $ el "input" [Property "value" (TxtProp ("" <> "kept"))] []
      assertEqual "the reader's text stays" [("value", "typed")]
        =<< N.propertyList (N.toNative (extract s1))
      s2 <- step s1 $ el "input" [Property "value" (TxtProp "other")] []
      assertEqual "a changed value is written" [("value", "other")]
        =<< N.propertyList (N.toNative (extract s2))

    -- The "value" special case in diffProp consults propertyEquals to avoid
    -- clobbering an input the user is typing into. The JS backend compares
    -- JSVals by reference here; wasm uses === and so does this backend.
    it "compares properties by value, not by reference" $ do
      element <- N.fromNative <$> N.newElement Nothing (ElemName "input")
      runMemDOM $ setProperty "value" (TxtProp "abc") (element :: Element)
      assertWith "a distinct but equal value compares equal"
        =<< runMemDOM (propertyEquals "value" (TxtProp ("ab" <> "c")) element)
      assertWith "a different value compares unequal" . not
        =<< runMemDOM (propertyEquals "value" (TxtProp "abd") element)

    -- The browser holds a JS number here, and `1 === "1"` is false. A slot
    -- that compared rendered text would wrongly call these equal and skip the
    -- write.
    it "does not conflate a numeric property with its string spelling" $ do
      element <- N.fromNative <$> N.newElement Nothing (ElemName "input")
      runMemDOM $ setProperty "value" (IntProp (1 :: Int)) (element :: Element)
      assertWith "the same number compares equal"
        =<< runMemDOM (propertyEquals "value" (IntProp (1 :: Int)) element)
      assertWith "the string \"1\" does not" . not
        =<< runMemDOM (propertyEquals "value" (TxtProp "1") element)

  describe "keyed reconciliation" $ do
    it "retains each child's node across a reorder" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ keyed "ul" [("a", item "A"), ("b", item "B"), ("c", item "C")]
      before <- childIdents s0
      s1 <- step s0 $ keyed "ul" [("c", item "C"), ("a", item "A"), ("b", item "B")]
      assertEqual "children are the same nodes, reordered"
        [before !! 2, before !! 0, before !! 1]
        =<< childIdents s1
      assertEqual "markup" "<ul><li>C</li><li>A</li><li>B</li></ul>" =<< snapshot s1

    it "retains surviving keys when one is removed" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ keyed "ul" [("a", item "A"), ("b", item "B"), ("c", item "C")]
      before <- childIdents s0
      s1 <- step s0 $ keyed "ul" [("a", item "A"), ("c", item "C")]
      assertEqual "only the removed key is gone"
        [before !! 0, before !! 2]
        =<< childIdents s1

    it "retains existing keys when a new one is inserted in the middle" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ keyed "ul" [("a", item "A"), ("c", item "C")]
      before <- childIdents s0
      s1 <- step s0 $ keyed "ul" [("a", item "A"), ("b", item "B"), ("c", item "C")]
      after <- childIdents s1
      assertEqual "old keys keep their nodes"
        [before !! 0, before !! 1]
        [after !! 0, after !! 2]
      assertWith "the new key is a new node" (after !! 1 `notElem` before)
      assertEqual "markup" "<ul><li>A</li><li>B</li><li>C</li></ul>" =<< snapshot s1

    it "updates a retained child's content without replacing it" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ keyed "ul" [("a", item "A")]
      before <- childIdents s0
      s1 <- step s0 $ keyed "ul" [("a", item "A prime")]
      assertEqual "node is reused" before =<< childIdents s1
      assertEqual "markup" "<ul><li>A prime</li></ul>" =<< snapshot s1

  describe "duplicate props" $ do
    it "settles on the last of two props with the same key, and stays there" $ do
      (vspec, _) <- newSpec
      let vdom = el "div" [attr "class" "a", attr "class" "b"] []
      s0 <- build vspec vdom
      assertEqual "build" "<div class=\"b\"></div>" =<< snapshot s0
      s1 <- step s0 vdom
      assertEqual "first patch" "<div class=\"b\"></div>" =<< snapshot s1
      s2 <- step s1 vdom
      assertEqual "second patch" "<div class=\"b\"></div>" =<< snapshot s2

    it "treats two children under one key as one child" $ do
      (vspec, _) <- newSpec
      let vdom = keyed "ul" [("a", item "first"), ("a", item "second"), ("b", item "other")]
      s0 <- build vspec vdom
      assertEqual "build" "<ul><li>second</li><li>other</li></ul>" =<< snapshot s0
      s1 <- step s0 vdom
      assertEqual "patch" "<ul><li>second</li><li>other</li></ul>" =<< snapshot s1

  describe "event handlers" $ do
    it "registers a listener for each handler prop" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "button" [Handler (EventType "click") handlerOptions (const (Just "clicked"))] []
      assertEqual "listener registered" ["click"]
        =<< N.listenerTypes (N.toNative (extract s))

    it "removes the listener when the handler prop is dropped" $ do
      (vspec, _) <- newSpec
      s0 <- build vspec $ el "button" [Handler (EventType "click") handlerOptions (const (Just "clicked"))] []
      s1 <- step s0 $ el "button" [] []
      assertEqual "listener removed" [] =<< N.listenerTypes (N.toNative (extract s1))

  describe "a handler's declared match" $ do
    let keydown options = el "div" [Handler (EventType "keydown") options (const (Just "pressed"))] []
        matching m = handlerOptions {preventDefault = True, matching = Just m}
        press s key extra = fire s "keydown" (Aeson.object (("key" .= key) : extra))
    it "asks the handler only about the events that match" $ do
      (vspec, emitted) <- newSpec
      s <- build vspec (keydown (matching (Keys [keyMatch "/", (keyMatch "s") {ctrlKey = Just True}])))
      press s ("a" :: Text) []
      press s ("/" :: Text) []
      -- A modifier the match says nothing of goes either way.
      press s ("/" :: Text) ["shiftKey" .= True]
      press s ("s" :: Text) []
      press s ("s" :: Text) ["ctrlKey" .= True]
      assertEqual "messages" ["pressed", "pressed", "pressed"] =<< readIORef emitted

    it "asks a handler with no match about every event, as before" $ do
      (vspec, emitted) <- newSpec
      let only key ev = if KE.key (KE.KeyboardEvent ev) == key then Just key else Nothing
      s <- build vspec (el "div" [Handler (EventType "keydown") handlerOptions {preventDefault = True} (only "x")] [])
      press s ("a" :: Text) []
      press s ("x" :: Text) []
      assertEqual "messages" ["x"] =<< readIORef emitted

    it "reads a plain left click, and every event for any" $ do
      (vspec, emitted) <- newSpec
      let click options = el "a" [Handler (EventType "click") options (const (Just "clicked"))] []
      plain <- build vspec (click (matching PlainLeftClick))
      fire plain "click" (Aeson.object [])
      fire plain "click" (Aeson.object ["button" .= (0 :: Int), "ctrlKey" .= True])
      fire plain "click" (Aeson.object ["button" .= (0 :: Int)])
      assertEqual "a plain click" ["clicked"] =<< readIORef emitted
      writeIORef emitted []
      anything <- build vspec (click (matching AnyEvent))
      fire anything "click" (Aeson.object [])
      fire anything "click" (Aeson.object ["button" .= (1 :: Int)])
      assertEqual "any click" ["clicked", "clicked"] =<< readIORef emitted

    it "follows a render that changes it, on the listener that stays" $ do
      (vspec, emitted) <- newSpec
      s0 <- build vspec (keydown (matching (Keys [keyMatch "a"])))
      before <- listenerIdents s0
      press s0 ("a" :: Text) []
      press s0 ("b" :: Text) []
      s1 <- step s0 (keydown (matching (Keys [keyMatch "b"])))
      assertEqual "the same listener" before =<< listenerIdents s1
      press s1 ("a" :: Text) []
      press s1 ("b" :: Text) []
      s2 <- step s1 (keydown handlerOptions)
      assertEqual "still the same listener" before =<< listenerIdents s2
      press s2 ("c" :: Text) []
      assertEqual "messages" ["pressed", "pressed", "pressed"] =<< readIORef emitted

  describe "halting" $
    it "detaches the rendered subtree from its parent" $ do
      (vspec, _) <- newSpec
      s <- build vspec $ el "div" [] [el "span" [] [Text "x"]]
      root <- N.newElement Nothing (ElemName "root")
      runMemDOM $ appendChild (extract s) (N.fromNative root)
      assertEqual "attached" 1 . length =<< N.childNodes root
      halt s
      assertEqual "detached" 0 . length =<< N.childNodes root

#endif
