module Data.Text.Format where

import Prelude

import Color (Color)
import Data.Array (singleton)
import Data.Either (Either(..)) as E
import Data.Either (Either)
import Data.Bounded (top, bottom)
import Data.Date (Date, year, month, day, weekday)
import Data.Time (Time, hour, minute)
import Data.Enum (class Enum, fromEnum, toEnum, pred, succ)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (class Newtype)
import Data.String (joinWith, take, length) as String
import Data.String.CodeUnits (singleton) as String
import Data.Tuple.Nested ((/\), type (/\))


newtype Indent = Indent Int
newtype FootnoteId = FootnoteId (Either Int String)
newtype Anchor = Anchor String
newtype ProgrammingLanguage = ProgrammingLanguage String
newtype Url = Url String
newtype Term = Term Node
newtype Definition = Definition Node
newtype TermAndDefinition = TAndD (Term /\ Definition)
newtype Caption = Caption String
newtype ImageParams =
        ImageParams
            { width :: ImageSide
            , height :: ImageSide
            , caption :: Caption
            }
newtype QuoteOf = QuoteOf String


derive instance Newtype Indent _
derive instance Newtype FootnoteId _
derive instance Newtype Anchor _
derive instance Newtype ProgrammingLanguage _
derive instance Newtype Url _
derive instance Newtype Term _
derive instance Newtype Definition _
derive instance Newtype TermAndDefinition _
derive instance Newtype Caption _
derive instance Newtype ImageParams _
derive instance Newtype QuoteOf _


derive newtype instance Show Indent
derive newtype instance Show FootnoteId
derive newtype instance Show Anchor
derive newtype instance Show ProgrammingLanguage
derive newtype instance Show Term
derive newtype instance Show Definition
derive newtype instance Show Caption
derive newtype instance Show QuoteOf

derive instance Eq Indent
derive instance Eq FootnoteId
derive instance Eq Anchor
derive instance Eq ProgrammingLanguage
derive instance Eq Url
derive instance Eq Term
derive instance Eq Definition
derive instance Eq TermAndDefinition
derive instance Eq Caption
derive instance Eq ImageParams
derive instance Eq QuoteOf
derive instance Eq HLevel
derive instance Ord HLevel


data Align
    = Left
    | Right
    | Center


data HLevel
    = H1
    | H2
    | H3
    | H4
    | H5
    | H6


data Format
    = Bold
    | Emphasis -- TODO: Emphasis & Italic could be different i.e. in LaTeX
    | Underline
    | Highlight
    | Blink
    | Inverse
    | Invisible
    | Strikethrough
    | Monospaced
    | Header HLevel (Maybe Anchor)
    | Quote (Maybe QuoteOf)
    | Verbatim
    | Link Url
    | InlineImage ImageParams Url
    | Footnote FootnoteId
    | LinkTo FootnoteId
    | Code ProgrammingLanguage
    | Define Term
    | Comment
    | FixedWidth
    | Sub
    | Sup
    | Fg (Either String Color)
    | Bg (Either String Color)
    -- TODO: Resize Smaller / Larger / Scale Number / Exact Px


-- data ListKind
--     = Ordered TheWay
--     | Unordered


data Bullet
    = None
    | Disc
    | Asterisk
    | Dash
    | Num
    | Circle
    | Alpha
    | AlphaInv
    | BCustom String
    -- ..


-- | The kind of the timestamp, as in `org`: just a moment or the scheduling of the task
data When
    = At
    | Scheduled
    | Deadline
    | Closed


-- | The date with optional time, only hours and minutes of the time are used
data Moment = Moment Date (Maybe Time)


-- | The repeater and/or the warning period, as in `org`: `+1w`, `++1d`, `.+1m`, `-2d`, `+1w -2d`
newtype Repeater = Repeater String


newtype Timestamp =
    Timestamp
        { when :: When
        , from :: Moment
        , to :: Maybe Moment
        , repeat :: Maybe Repeater
        }


derive instance Eq When
derive instance Eq Moment
derive instance Newtype Repeater _
derive instance Eq Repeater
derive instance Newtype Timestamp _
derive instance Eq Timestamp


newtype ChunkId = ChunkId String
newtype ChunkClass = ChunkClass String


data WrapKind
    = Block
    | Inline


data Node
    = Empty
    | Plain String
    | Format Format Node
    | Align Align Node
    | Split Node Node
    | Pair Node Node
    | Join Node (Array Node)
    | Wrap Node Node Node
    | Para (Array Node)
    | Nest Indent (Array Node)
    | Newline
    | Image ImageParams Url
    | List Bullet Node (Array Node) -- The root `Node`` is optional (if `Empty`) header of the list
    | DefList (Array TermAndDefinition)
    -- | Table (Array (Node /\ Array Node))
    | Table (Array Node) (Array (Array Node))
    | WithId WrapKind ChunkId Node
    | WithClass WrapKind ChunkClass Node
    | Hr
    | Newpage
    | Pagebreak (Maybe Int)
    | Custom String (Array (String /\ String)) Node
    | Stamp Timestamp


-- TODO: binary operators for tags
-- TODO: empty tag

data ImageSide -- FIXME: reuse come other type
    = Auto
    | Px Int


derive instance Eq Align
derive instance Eq Format
derive instance Eq Bullet
derive instance Eq ChunkId
derive instance Eq ChunkClass
derive instance Eq WrapKind
derive instance Eq ImageSide
derive instance Eq Node


-- | The old name of `Node`, kept for a while: `Node` doesn't mix with the tags (labels) of the projects using it.
-- | Being an alias, it has no constructors: `import Data.Text.Format (Tag(..))` has to be `(Node(..))` now.
type Tag = Node


instance Semigroup Node where
    append :: Node -> Node -> Node
    append = Pair


hr :: Node
hr = Hr


nil :: Node
nil = Empty


s :: String -> Node
s = plain


plain :: String -> Node
plain = Plain


lefts :: String -> Node
lefts = left <<< plain


left :: Node -> Node
left = Align Left


rights :: String -> Node
rights = right <<< plain


right :: Node -> Node
right = Align Right


centers :: String -> Node
centers = center <<< plain


center :: Node -> Node
center = Align Center


bolds :: String -> Node
bolds = bold <<< plain


bold :: Node -> Node
bold = Format Bold


em :: Node -> Node
em = Format Emphasis


i :: Node -> Node
i = Format Emphasis


u :: Node -> Node
u = Format Underline


thru :: Node -> Node
thru = Format Strikethrough


mono :: Node -> Node
mono = Format Monospaced


underlines :: String -> Node
underlines = underline <<< plain


underline :: Node -> Node
underline = Format Underline


blinks :: String -> Node
blinks = blink <<< plain


blink :: Node -> Node
blink = Format Blink


inverses :: String -> Node
inverses = inverse <<< plain


inverse :: Node -> Node
inverse = Format Inverse


invisibles :: String -> Node
invisibles = invisible <<< plain


invisible :: Node -> Node
invisible = Format Invisible


wrap :: Node -> Node -> Node -> Node
wrap = Wrap


wraps :: String -> String -> Node -> Node
wraps l r = Wrap (Plain l) (Plain r)


url :: String -> Url
url = Url


link :: Url -> Node -> Node
link = Format <<< Link


icaption :: String -> Caption
icaption = Caption


auto_ip :: ImageParams
auto_ip = ImageParams { width : Auto, height : Auto, caption : Caption "" }


img :: Url -> Node
img = imgp auto_ip


imgc :: Caption -> Url -> Node
imgc = imgp <<< cauto


imgp :: ImageParams -> Url -> Node
imgp par = Image par


iimg :: Url -> Node -> Node
iimg = iimgp auto_ip


iimgc :: Caption -> Url -> Node -> Node
iimgc caption = iimgp $ ImageParams { width : Auto, height : Auto, caption  }


iimgp :: ImageParams -> Url -> Node -> Node
iimgp par = Format <<< InlineImage par


sized :: { w :: Int, h :: Int } -> ImageParams
sized = csized $ Caption ""


csized :: Caption -> { w :: Int, h :: Int } -> ImageParams
csized caption { w, h } = ImageParams { width : Px w, height : Px h, caption }


cauto :: Caption -> ImageParams
cauto caption = ImageParams { width : Auto, height : Auto, caption }


ftn :: String -> Node -> Node
ftn = Format <<< Footnote <<< FootnoteId <<< E.Right


ftni :: Int -> Node -> Node
ftni = Format <<< Footnote <<< FootnoteId <<< E.Left


to_ftn :: String -> Node -> Node
to_ftn = Format <<< LinkTo <<< FootnoteId <<< E.Right


to_ftni :: Int -> Node -> Node
to_ftni = Format <<< LinkTo <<< FootnoteId <<< E.Left



h :: Int -> Node -> Node
h lvl = Format $ Header (hLevelFromInt lvl) Nothing


h' :: Int -> String -> Node -> Node
h' lvl = Format <<< Header (hLevelFromInt lvl) <<< Just <<< Anchor


h1 = h 1 :: Node -> Node
h2 = h 2 :: Node -> Node
h3 = h 3 :: Node -> Node
h4 = h 4 :: Node -> Node
h5 = h 5 :: Node -> Node
h6 = h 6 :: Node -> Node


h1' = h' 1 :: String -> Node -> Node
h2' = h' 2 :: String -> Node -> Node
h3' = h' 3 :: String -> Node -> Node
h4' = h' 4 :: String -> Node -> Node
h5' = h' 5 :: String -> Node -> Node
h6' = h' 6 :: String -> Node -> Node


define :: String -> Node -> Node
define = Format <<< Define <<< Term <<< Plain


dt :: Node -> Node -> TermAndDefinition
dt term def = TAndD $ Term term /\ Definition def


dl :: Array TermAndDefinition -> Node
dl = DefList


f :: Format -> Node -> Node
f = Format


none = None :: Bullet
disk = Disc :: Bullet
asterisk = Asterisk :: Bullet
dash = Dash :: Bullet
num = Num :: Bullet
alpha = Alpha :: Bullet
circle = Circle :: Bullet
nalpha = AlphaInv :: Bullet
bcustom = BCustom :: String -> Bullet


list :: Node -> Array Node -> Node
list = List Dash


list_ :: Array Node -> Node
list_ = List Dash Empty


listb :: Bullet -> Node -> Array Node -> Node
listb = List


listb_ :: Bullet -> Array Node -> Node
listb_ bul = List bul Empty


stack :: Array Node -> Node
stack = Para


paras :: Array Node -> Node
paras = joinWith blank


fgcs :: Color -> String -> Node
fgcs c = fgc c <<< plain


fgc :: Color -> Node -> Node
fgc = Format <<< Fg <<< E.Right


fgs :: String -> String -> Node
fgs cs = fg cs <<< plain


fg :: String -> Node -> Node
fg = Format <<< Fg <<< E.Left


bgcs :: Color -> String -> Node
bgcs c = bgc c <<< plain


bgc :: Color -> Node -> Node
bgc = Format <<< Bg <<< E.Right


bgs :: String -> String -> Node
bgs cs = bg cs <<< plain


bg :: String -> Node -> Node
bg = Format <<< Bg <<< E.Left


split :: Node -> Node -> Node
split = Split


nl :: Node
nl = Newline


nest :: Int -> Array Node -> Node
nest n = Nest $ Indent n


indent :: Int -> Node -> Node
indent n = nest n <<< singleton


group :: Array Node -> Node
group = nest 0


joinWith :: Node -> Array Node -> Node
joinWith = Join


code :: String -> String -> Node
code pl = Format (Code $ ProgrammingLanguage pl) <<< Plain


tableh :: Array Node -> Array (Array Node) -> Node
tableh = Table


table :: Array (Array Node) -> Node
table = tableh []


quote :: Node -> Node
quote = Format $ Quote Nothing


quote_by :: QuoteOf -> Node -> Node
quote_by = Format <<< Quote <<< Just


of_ :: String -> QuoteOf
of_ = QuoteOf


space :: Node
space = plain " "


mark :: Node -> Node -> Node
mark m c = m <> space <> c


sub :: Node -> Node
sub = Format $ Sub


sup :: Node -> Node
sup = Format $ Sup


newpage :: Node
newpage = Newpage


pagebreak :: Node
pagebreak = Pagebreak Nothing


pagebreakAt :: Int -> Node
pagebreakAt = Pagebreak <<< Just


id :: String -> Node -> Node
id = WithId Inline <<< ChunkId


_class :: String -> Node -> Node
_class = WithClass Inline <<< ChunkClass


bl_id :: String -> Node -> Node
bl_id = WithId Block <<< ChunkId


bl_class :: String -> Node -> Node
bl_class = WithClass Block <<< ChunkClass


custom :: String -> Node -> Node
custom name = Custom name []


custom_ :: String -> Array (String /\ String) -> Node -> Node
custom_ = Custom


_null :: Node -> Node
_null = identity -- to mark some tag with a plan to replace it with another one in future


-- TODO: also convert to tree
traverse :: (Node -> Node) -> Node -> Node
traverse f = case _ of
    Format format tag -> f $ Format format $ traverse f tag
    Align align tag -> f $ Align align $ traverse f tag
    Split tagA tagB -> f $ Split (traverse f tagA) (traverse f tagB)
    Pair tagA tagB -> f $ Pair (traverse f tagA) (traverse f tagB)
    Join with tags -> f $ Join (traverse f with) $ traverse f <$> tags
    Wrap tagA tagB tagC -> f $ Wrap (traverse f tagA) (traverse f tagB) (traverse f tagC)
    Para tags -> f $ Para $ traverse f <$> tags
    Nest indent tags -> f $ Nest indent $ traverse f <$> tags
    List bullet hTag tags -> f $ List bullet (traverse f hTag) $ traverse f <$> tags
    Table headers cells -> f $ Table (traverse f <$> headers) (map (traverse f) <$> cells)
    DefList defs -> f $ DefList $ traverseDef <$> defs
    Image params url -> f $ Image params url
    Plain str -> f $ Plain str
    Newline -> f Newline
    Empty -> f Empty
    Hr -> f Hr
    Newpage -> f Newpage
    Pagebreak n -> f $ Pagebreak n
    WithId wk id tag -> f $ WithId wk id $ traverse f tag
    WithClass wk cl tag -> f $ WithClass wk cl $ traverse f tag
    Custom name args tag -> f $ Custom name args $ traverse f tag
    Stamp timestamp -> f $ Stamp timestamp
    where
        traverseDef :: TermAndDefinition -> TermAndDefinition
        traverseDef (TAndD (Term termTag /\ Definition defTag)) =
             TAndD $ Term (traverse f termTag) /\ Definition (traverse f defTag)



stamp :: When -> Moment -> Node
stamp when from = Stamp $ Timestamp { when, from, to : Nothing, repeat : Nothing }


-- | `2024-05-01` or `2024-05-01 10:30`
momentToString :: Moment -> String
momentToString (Moment date mbTime) =
    dateToString date <> case mbTime of
        Just time -> " " <> timeToString time
        Nothing -> ""


-- | `2024-05-01` or `2024-05-01T10:30`, as in HTML
momentToIsoString :: Moment -> String
momentToIsoString (Moment date mbTime) =
    dateToString date <> case mbTime of
        Just time -> "T" <> timeToString time
        Nothing -> ""


-- | `2024-05-01 Wed` or `2024-05-01 Wed 10:30`, as in `org`
momentToOrgString :: Moment -> String
momentToOrgString (Moment date mbTime) =
    dateToString date <> " " <> String.take 3 (show $ weekday date) <> case mbTime of
        Just time -> " " <> timeToString time
        Nothing -> ""


dateToString :: Date -> String
dateToString date =
    pad 4 (fromEnum $ year date) <> "-" <> pad 2 (fromEnum $ month date) <> "-" <> pad 2 (fromEnum $ day date)


timeToString :: Time -> String
timeToString time =
    pad 2 (fromEnum $ hour time) <> ":" <> pad 2 (fromEnum $ minute time)


pad :: Int -> Int -> String
pad n v = go $ show v
    where
        go str = if String.length str < n then go ("0" <> str) else str


-- | The human-readable timestamp: `scheduled 2024-05-01 10:30 – 2024-05-03 (+1w)`
timestampToString :: Timestamp -> String
timestampToString (Timestamp ts) =
    whenPrefix ts.when
        <> momentToString ts.from
        <> (case ts.to of
                Just to -> " – " <> momentToString to
                Nothing -> "")
        <> (case ts.repeat of
                Just (Repeater repeater) -> " (" <> repeater <> ")"
                Nothing -> "")
    where
        whenPrefix = case _ of
            At -> ""
            Scheduled -> "scheduled "
            Deadline -> "deadline "
            Closed -> "closed "


-- | The `org` timestamp: `SCHEDULED: <2024-05-01 Wed 10:30 +1w>`, `<2024-05-01 Wed>--<2024-05-03 Fri>`, `CLOSED: [2024-05-01 Wed]`
timestampToOrgString :: Timestamp -> String
timestampToOrgString (Timestamp ts) =
    whenPrefix ts.when
        <> wrap (momentToOrgString ts.from <> repeater)
        <> (case ts.to of
                Just to -> "--" <> wrap (momentToOrgString to <> repeater)
                Nothing -> "")
    where
        repeater = case ts.repeat of
            Just (Repeater str) -> " " <> str
            Nothing -> ""
        wrap str = case ts.when of
            Closed -> "[" <> str <> "]"
            _ -> "<" <> str <> ">"
        whenPrefix = case _ of
            At -> ""
            Scheduled -> "SCHEDULED: "
            Deadline -> "DEADLINE: "
            Closed -> "CLOSED: "


instance Show When where
    show = case _ of
        At -> "at"
        Scheduled -> "scheduled"
        Deadline -> "deadline"
        Closed -> "closed"


instance Show Moment where
    show = momentToString


instance Show Timestamp where
    show = timestampToString


levelUp :: Node -> Node
levelUp = traverse $ case _ of
    Format (Header level anchor) tag -> Format (Header (fromMaybe top $ succ level) anchor) tag
    tag -> tag


levelDown :: Node -> Node
levelDown = traverse $ case _ of
    Format (Header level anchor) tag -> Format (Header (fromMaybe bottom $ pred level) anchor) tag
    tag -> tag


-- TODO: indent left / right


blank :: Node
blank = nl <> nl


class Formatter a where
    format :: a -> Node


instance Formatter Node where
    format = identity


bulletPrefix :: Int -> Bullet -> String
bulletPrefix index = case _ of
    None -> ""
    Disc -> "•"
    Asterisk -> "*"
    Dash -> "-"
    Circle -> "o" -- FIXME
    Alpha ->    String.singleton (fromMaybe 'a' $ toEnum $ fromEnum 'a' + index) <> "."
    AlphaInv -> String.singleton (fromMaybe 'z' $ toEnum $ fromEnum 'z' - index) <> "."
    Num ->      String.singleton (fromMaybe '1' $ toEnum $ fromEnum '1' + index) <> "."
    BCustom str -> str


{-
disc	Default value. The marker is a filled circle
armenian	The marker is traditional Armenian numbering
circle	The marker is a circle
cjk-ideographic	The marker is plain ideographic numbers
decimal	The marker is a number
decimal-leading-zero	The marker is a number with leading zeros (01, 02, 03, etc.)
georgian	The marker is traditional Georgian numbering
hebrew	The marker is traditional Hebrew numbering
hiragana	The marker is traditional Hiragana numbering
hiragana-iroha	The marker is traditional Hiragana iroha numbering
katakana	The marker is traditional Katakana numbering
katakana-iroha	The marker is traditional Katakana iroha numbering
lower-alpha	The marker is lower-alpha (a, b, c, d, e, etc.)
lower-greek	The marker is lower-greek
lower-latin	The marker is lower-latin (a, b, c, d, e, etc.)
lower-roman	The marker is lower-roman (i, ii, iii, iv, v, etc.)
none	No marker is shown
square	The marker is a square
upper-alpha	The marker is upper-alpha (A, B, C, D, E, etc.)
upper-greek	The marker is upper-greek
upper-latin	The marker is upper-latin (A, B, C, D, E, etc.)
upper-roman	The marker is upper-roman (I, II, III, IV, V, etc.)
-}


instance Bounded HLevel where
    top = H1
    bottom = H6


instance Enum HLevel where
    succ = case _ of
        H1 -> Nothing
        H2 -> Just H1
        H3 -> Just H2
        H4 -> Just H3
        H5 -> Just H4
        H6 -> Just H5
    pred = case _ of
        H1 -> Just H2
        H2 -> Just H3
        H3 -> Just H4
        H4 -> Just H5
        H5 -> Just H6
        H6 -> Nothing


hLevelToInt :: HLevel -> Int
hLevelToInt = case _ of
    H1 -> 1
    H2 -> 2
    H3 -> 3
    H4 -> 4
    H5 -> 5
    H6 -> 6


hLevelFromInt :: Int -> HLevel
hLevelFromInt = case _ of
    0 -> H1
    1 -> H1
    2 -> H2
    3 -> H3
    4 -> H4
    5 -> H5
    6 -> H6
    n -> if n < 0 then top else bottom


-- TODO: do syntax?

instance Show WrapKind where
    show = case _ of
        Block -> "block"
        Inline -> "inline"


instance Show Node where
    show = case _ of
        Empty -> just "empty"
        Plain str -> wrap "plain" str
        Align align tag -> wraparg "align" (show align) $ show tag
        Format format tag -> case format of
            Fg (E.Left colorStr) -> wraparg "fg" (show colorStr) $ show tag
            Fg (E.Right color) -> wraparg "fg" (show color) $ show tag
            Bg (E.Left colorStr) -> wraparg "bg" (show colorStr) $ show tag
            Bg (E.Right color) -> wraparg "bg" (show color) $ show tag
            Link (Url url) -> wraptag2 "link" (show tag) url
            LinkTo (FootnoteId ftnId) ->
                case ftnId of
                    E.Left ftnIntId -> wraptag2 "link" (show tag) $ wrap "ftn#" $ show ftnIntId
                    E.Right ftnStrId -> wraptag2 "link" (show tag) $ wrap "ftn" $ ftnStrId
            Define (Term term) -> let definition = tag in wraptag2 "def" (show term) $ show definition
            Comment -> wrap "comment" $ show tag
            Footnote (FootnoteId ftnId) ->
                case ftnId of
                    E.Left ftnIntId -> wraparg "footnote" ("#" <> show ftnIntId) $ show tag
                    E.Right ftnStrId -> wraparg "footnote" ftnStrId $ show tag
            InlineImage imgParams (Url url) -> let title = tag in wraparg2 "image" (show title) (show imgParams) $ show url
            _ -> wraparg "format" (show format) $ show tag
        Split tag1 tag2 -> wraptag2 "split" (show tag1) $ show tag2
        Pair tag1 tag2 -> wraptag2 "pair" (show tag1) $ show tag2
        Para tags -> wraplist "para" $ show <$> tags
        Newline -> just "nl"
        Hr -> just "hr"
        Newpage -> just "newpage"
        Pagebreak mbPriority -> case mbPriority of
            Just n -> wrap "pagebreak" $ show n
            Nothing -> just "pagebreak"
        Nest indent tags -> wraplistarg "nest" (show indent) $ show <$> tags
        Join tag tags -> wraplistarg "join" (show tag) $ show <$> tags
        Wrap start end tag -> wraparg2 "wrap" (show start) (show end) $ show tag
        Image imgParams (Url url) -> wraparg "image" (show imgParams) $ show url
        List bullet tag tags -> wraplistarg2 "list" (show bullet) (show tag) $ show <$> tags
        DefList definitions -> wraplist "list" $ show <$> definitions
        Table headers rows -> wrap "table" $ (wrap "header" $ String.joinWith "," $ show <$> headers) <> "|" <> (wraplist "row" $ wraplist "column" <$> map show <$> rows)
        WithId wrapKind (ChunkId chunkId) tag -> wraparg2 "with-id" (show wrapKind) chunkId $ show tag
        WithClass wrapKind (ChunkClass chunkClass) tag -> wraparg2 "with-class" (show wrapKind) chunkClass $ show tag
        Custom name args tag -> wraparg "custom" name $ show tag
        Stamp timestamp -> wrap "stamp" $ show timestamp
        where
            just title = "(" <> title <> ")"
            wrap title v = "(" <> title <> ":" <> v <> ")"
            wraparg title arg v = "(" <> title <> "(" <> arg <> "):" <> v <> ")"
            wraparg2 title arg1 arg2 v = "(" <> title <> "(" <> arg1 <> "," <> arg2 <> "):" <> v <> ")"
            wraptag2 title tag1 tag2 = "(" <> title <> ":" <> tag1 <> "," <> tag2 <> ")"
            wraplist title vals = "(" <> title <> ":" <> String.joinWith "," vals <> ")"
            wraplistarg title arg vals = "(" <> title <> "(" <> arg <> "):" <> String.joinWith "," vals <> ")"
            wraplistarg2 title arg1 arg2 vals = "(" <> title <> "(" <> arg1 <> "," <> arg2 <> "):" <> String.joinWith "," vals <> ")"
            -- tableitems t ts = show t <> ":" <> String.joinWith "," (show <$> ts)


instance Show Align where
    show Left = "left"
    show Right = "right"
    show Center = "center"


instance Show Bullet where
    show None = "none"
    show Disc = "disc"
    show Asterisk = "asterisk"
    show Dash = "dash"
    show Circle = "circle"
    show Alpha = "alpha"
    show AlphaInv = "alphainv"
    show Num = "num"
    show (BCustom str) = "custom:" <> str


instance Show HLevel where
    show = case _ of
        H1 -> "H1"
        H2 -> "H2"
        H3 -> "H3"
        H4 -> "H4"
        H5 -> "H5"
        H6 -> "H6"


instance Show Format where
    show = case _ of
        Bold -> "bold"
        Emphasis -> "emphasis"
        Underline -> "underline"
        Highlight -> "highlight"
        Blink -> "blink"
        Inverse -> "inverse"
        Invisible -> "invisible"
        Strikethrough -> "striked"
        Monospaced -> "mono"
        FixedWidth -> "fixed"
        Quote mbAuthor -> "quote" <> case mbAuthor of
            Just (QuoteOf author) -> "(" <> author <> ")"
            Nothing -> ""
        Sub -> "sub"
        Sup -> "sup"
        Verbatim -> "verbatim"
        Footnote ftnId -> "footnote#" <> show ftnId
        Code lang -> "code:" <> show lang
        Header level anchor -> "header#" <> show level <> case anchor of
                                            Just anchor -> "{" <> show anchor <> "}"
                                            Nothing -> ""
        Link (Url url) -> "link:" <> show url
        InlineImage _ (Url url) -> "inline-image:" <> show url
        LinkTo (FootnoteId ftnId) -> case ftnId of
            E.Left intId -> "footnote:#" <> show intId
            E.Right strId -> "footnote:" <> strId
        Define (Term term) -> "define:" <> show term
        Comment -> "comment"
        Fg ecolor ->
            "fg(" <> case ecolor of
                    E.Left colorStr -> show colorStr
                    E.Right color -> show color <> ")"
        Bg ecolor ->
            "bg(" <> case ecolor of
                    E.Left colorStr -> show colorStr
                    E.Right color -> show color <> ")"


instance Show TermAndDefinition where
    show (TAndD (Term term /\ Definition def)) = "(" <> show term <> " :: " <> show def <> ")"


instance Show ImageSide where
    show = case _ of
        Auto -> "auto"
        Px n -> show n <> "px"


instance Show ImageParams where
    show (ImageParams rec) = "{" <> show rec.width <> "x" <> show rec.height <> "," <> show rec.caption <> "}"