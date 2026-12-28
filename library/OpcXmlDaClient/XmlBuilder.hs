-- |
-- A utility library providing automatic namespacing,
-- which is required in handling of custom value types by the OPC protocol.
module OpcXmlDaClient.XmlBuilder
  ( -- * ByteString
    elementXml,

    -- * Element
    Element,
    element,

    -- * Node
    Node,
    elementNode,
    contentNode,
    astNode,

    -- * Content
    Content,
    textContent,
    qNameContent,

    -- * QName
    QName,
    namespacedQName,
    unnamespacedQName,
  )
where

import qualified Data.ByteString.Lazy as Lbs
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.XML.Types as XmlTypes
import OpcXmlDaClient.Base.Prelude
import qualified OpcXmlDaClient.XmlBuilder.Identified as Identified
import qualified Text.XML as Xml
import qualified Text.XML.Unresolved as XmlUnresolved

-- *

elementXml :: Element -> ByteString
elementXml (Element namespacedElement) =
  case runNamespaced namespacedElement of
    (element, namespaces) ->
      let document = Xml.Document (Xml.Prologue [] Nothing []) element []
          renderingSettings = def {Xml.rsNamespaces = fmap swap namespaces}
       in Lbs.toStrict (XmlUnresolved.renderLBS renderingSettings (referenceWhitespace (Xml.toXMLDocument document)))

-- |
-- Replace with character references the white space characters,
-- which an XML 1.0 processor would otherwise normalise away
-- (sections 2.11 and 3.3.3):
-- CR in text and CR, LF and TAB in attribute values.
--
-- The renderer of xml-conduit does not do that itself,
-- and only the unresolved representation lets us emit references.
referenceWhitespace :: XmlTypes.Document -> XmlTypes.Document
referenceWhitespace (XmlTypes.Document prologue root epilogue) =
  XmlTypes.Document prologue (inElement root) epilogue
  where
    inElement (XmlTypes.Element name attrs nodes) =
      XmlTypes.Element
        name
        (fmap (fmap (concatMap (reference "\r\n\t"))) attrs)
        (concatMap inNode nodes)
    inNode = \case
      XmlTypes.NodeElement x -> [XmlTypes.NodeElement (inElement x)]
      XmlTypes.NodeContent x -> XmlTypes.NodeContent <$> reference "\r" x
      x -> [x]
    -- Content without such characters is kept as is, even when empty,
    -- since an empty node prevents the self-closing form of an element.
    reference :: [Char] -> XmlTypes.Content -> [XmlTypes.Content]
    reference chars = \case
      XmlTypes.ContentText text
        | Text.any (`elem` chars) text ->
          fmap piece (Text.groupBy (\a b -> notElem a chars && notElem b chars) text)
      x -> [x]
      where
        piece x = case Text.uncons x of
          Just (c, _) | elem c chars -> XmlTypes.ContentEntity ("#" <> showText (ord c))
          _ -> XmlTypes.ContentText x

-- *

newtype Element = Element (Namespaced Xml.Element)

element :: QName -> [(QName, Content)] -> [Node] -> Element
element (QName qName) attrList nodeList =
  Element $
    Xml.Element
      <$> qName
      <*> fmap Map.fromList (traverse attr attrList)
      <*> traverse runNode nodeList
  where
    attr (QName name, Content content) =
      (,) <$> name <*> content

-- *

newtype Node = Node {runNode :: Namespaced Xml.Node}

elementNode :: Element -> Node
elementNode (Element a) = Node (fmap Xml.NodeElement a)

contentNode :: Content -> Node
contentNode (Content a) = Node (fmap Xml.NodeContent a)

astNode :: Xml.Node -> Node
astNode = Node . pure

-- *

newtype Content = Content (Namespaced Text)

instance IsString Content where
  fromString = textContent . fromString

textContent :: Text -> Content
textContent text =
  Content (pure text)

qNameContent :: QName -> Content
qNameContent (QName qName) =
  Content (fmap renderName qName)
  where
    renderName (Xml.Name name _ prefix) =
      maybe name (\prefix -> prefix <> ":" <> name) prefix

-- *

newtype QName = QName (Namespaced Xml.Name)

instance IsString QName where
  fromString = unnamespacedQName . fromString

-- |
-- Namespaced QName.
namespacedQName ::
  -- | Namespace URI.
  Text ->
  -- | Name.
  Text ->
  QName
namespacedQName uri name =
  QName (Identified.identifying uri (\prefix -> Xml.Name name (Just uri) (Just prefix)))

-- |
-- Unnamespaced QName.
unnamespacedQName :: Text -> QName
unnamespacedQName name =
  QName (pure (Xml.Name name Nothing Nothing))

-- *

type Namespaced = Identified.Identified Text Text

runNamespaced :: Namespaced a -> (a, [(Text, Text)])
runNamespaced identified =
  Identified.run identified alias
  where
    alias x = "ns" <> fromString (show (succ x))
