module Data.Text.Input.Org.Table
    ( parse
    , isTable
    ) where

{- The tables in the `org-mode` format:

   | Name | Year |
   |------+------|
   | <l>  | <r>  |
   | Doom | 1993 |

   - every line is a row and starts with `|`, the closing `|` is optional;
   - the cells are separated with `|`, `\|` is the `|` inside the cell;
   - the rows before the first separator line (`|---+---|`) are the header, when there is only one of them;
   - the other separator lines are skipped;
   - the row of the alignment cookies (`<l>`, `<c>`, `<r>`, optionally with the width: `<l10>`, `<10>`) aligns its columns;
   - the empty lines are skipped. -}

import Prelude

import Data.Array as Array
import Data.Foldable (all, any)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), split, trim, take, drop, length, null, replaceAll) as String
import Data.String.CodeUnits (toCharArray) as String

import Data.Text.Format (Node(..), Align(..))


data Line
    = Row (Array String)
    | Separator


-- | All the non-empty lines start with `|` and there is at least one of them
isTable :: String -> Boolean
isTable src =
    let lines = nonEmptyLines src
    in not (Array.null lines) && all (\line -> String.take 1 line == "|") lines


-- | The `Table` tag, the content of the cells is converted with the given function
parse :: (String -> Node) -> String -> Maybe Node
parse cellTag src =
    if not $ isTable src then Nothing
    else
        let
            lines = toLine <$> nonEmptyLines src
            -- the alignment cookies apply to the whole column
            aligns = fromMaybe [] $ Array.findMap alignmentsOf lines
            withoutCookies = Array.filter (alignmentsOf >>> (_ == Nothing)) lines
            mbHeader = case Array.span isRow withoutCookies of
                { init : [ Row header ], rest } | Just { head : Separator } <- Array.uncons rest -> Just header
                _ -> Nothing
            bodyLines = case mbHeader of
                Just _ -> Array.drop 2 withoutCookies
                Nothing -> withoutCookies
            rows = Array.mapMaybe rowCells bodyLines
            toTags cells = Array.mapWithIndex (\idx cell -> align (Array.index aligns idx # join) $ cellTag cell) cells
        in
            Just $ Table (maybe [] toTags mbHeader) (toTags <$> rows)
    where
        isRow (Row _) = true
        isRow Separator = false
        rowCells (Row cells) = Just cells
        rowCells Separator = Nothing
        align (Just alignment) tag = Align alignment tag
        align Nothing tag = tag


nonEmptyLines :: String -> Array String
nonEmptyLines =
    String.split (String.Pattern "\n") >>> map String.trim >>> Array.filter (not <<< String.null)


toLine :: String -> Line
toLine line =
    if String.take 2 line == "|-" then Separator
    else Row $ cellsOf line


-- | Splits by `|`, but not by `\|`
cellsOf :: String -> Array String
cellsOf line =
    let
        inner = String.drop 1 line
        -- the closing `|` is optional
        parts = rejoinEscaped $ String.split (String.Pattern "|") inner
        cells = case Array.unsnoc parts of
            Just { init, last } | String.trim last == "" -> init
            _ -> parts
    in
        String.trim <<< String.replaceAll (String.Pattern "\\|") (String.Replacement "|") <$> cells
    where
        rejoinEscaped = Array.foldl add []
        add acc part =
            case Array.unsnoc acc of
                Just { init, last } | endsWithBackslash last -> Array.snoc init $ last <> "|" <> part
                _ -> Array.snoc acc part
        endsWithBackslash str = String.length str > 0 && String.drop (String.length str - 1) str == "\\"


-- | The alignments of the columns when the line is the row of the alignment cookies
alignmentsOf :: Line -> Maybe (Array (Maybe Align))
alignmentsOf = case _ of
    Separator -> Nothing
    Row cells ->
        let cookies = cookieOf <$> cells
        in
            if all (_ /= Nothing) cookies && any (_ /= "") cells
                then Just $ join <$> cookies
                else Nothing
    where
        -- `Just Nothing` is the empty cell or the cookie with the width only
        cookieOf :: String -> Maybe (Maybe Align)
        cookieOf "" = Just Nothing
        cookieOf cell =
            case String.toCharArray cell of
                chars | Array.head chars == Just '<' && Array.last chars == Just '>' ->
                    let inner = Array.slice 1 (Array.length chars - 1) chars
                    in case Array.uncons inner of
                        Just { head, tail } | all isDigit tail ->
                            case head of
                                'l' -> Just $ Just Left
                                'c' -> Just $ Just Center
                                'r' -> Just $ Just Right
                                _ | isDigit head -> Just Nothing
                                _ -> Nothing
                        _ -> Nothing
                _ -> Nothing
        isDigit c = c >= '0' && c <= '9'
