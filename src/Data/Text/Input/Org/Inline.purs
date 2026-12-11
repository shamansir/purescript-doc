module Data.Text.Input.Org.Inline
    ( parse
    ) where

{- The inline markup of `org-mode`, as in the headlines or the property values:

   - `*bold*`, `/italic/`, `_underline_`, `+strike-through+`;
   - `=verbatim=` and `~code~`, their content is taken as it is;
   - `[[url][description]]` and `[[url]]`;
   - `^{superscript}` and `_{subscript}`, only with the braces.

   The emphasis markers follow the rules of `org-mode`: the opening one is at the start or after the whitespace or one of `({'"-`,
   the closing one is at the end or before the whitespace or one of `-.,:!?;'")}[`, the content doesn't start or end with the whitespace.
   Everything else is the plain text. -}

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (fromCharArray, toCharArray) as String

import Data.Text.Format (Node(..), Format(..), Url(..), ProgrammingLanguage(..))


parse :: String -> Node
parse = String.toCharArray >>> parseChars >>> sequence


parseChars :: Array Char -> Array Node
parseChars chars = go 0 [] []
    where
        len = Array.length chars
        at i = Array.index chars i
        go :: Int -> Array Char -> Array Node -> Array Node
        go i plain acc =
            if i >= len then flush plain acc
            else case element i of
                Just { tag, next } -> go next [] $ Array.snoc (flush plain acc) tag
                Nothing -> go (i + 1) (Array.snoc plain $ charAt i) acc
        charAt i = case at i of
            Just c -> c
            Nothing -> ' '
        flush plain acc =
            if Array.null plain then acc
            else Array.snoc acc $ Plain $ String.fromCharArray plain

        element :: Int -> Maybe { tag :: Node, next :: Int }
        element i = link i `or` script i `or` emphasis i

        or (Just v) _ = Just v
        or Nothing other = other

        -- `[[url][description]]` or `[[url]]`
        link i =
            if at i == Just '[' && at (i + 1) == Just '['
                then indexFrom (i + 2) (\j -> at j == Just ']' && at (j + 1) == Just ']') <#> \close ->
                    let
                        inner = slice (i + 2) close
                        tag = case Array.find (\idx -> Array.index inner idx == Just ']' && Array.index inner (idx + 1) == Just '[') (Array.range 0 (Array.length inner - 2)) of
                            Just split ->
                                let url = String.fromCharArray $ Array.take split inner
                                    desc = Array.drop (split + 2) inner
                                in Format (Link $ Url url) $ sequence $ parseChars desc
                            Nothing ->
                                let url = String.fromCharArray inner
                                in Format (Link $ Url url) $ Plain url
                    in { tag, next : close + 2 }
                else Nothing

        -- `^{...}` or `_{...}`, not at the start
        script i =
            case at i, at (i + 1) of
                Just marker, Just '{' | i > 0 && (marker == '^' || marker == '_') ->
                    indexFrom (i + 2) (\j -> at j == Just '}') <#> \close ->
                        { tag : Format (if marker == '^' then Sup else Sub) $ sequence $ parseChars $ slice (i + 2) close
                        , next : close + 1
                        }
                _, _ -> Nothing

        emphasis i =
            case at i of
                Just marker | Just format <- formatOf marker, preOk i, Just first <- at (i + 1), not (isSpace first) ->
                    indexFrom (i + 2) (\j -> at j == Just marker && notSpaceAt (j - 1) && postOk (j + 1)) <#> \close ->
                        let inner = slice (i + 1) close
                        in
                            { tag : Format format $ if literal marker then Plain (String.fromCharArray inner) else sequence $ parseChars inner
                            , next : close + 1
                            }
                _ -> Nothing

        preOk i = i == 0 || case at (i - 1) of
            Just c -> isSpace c || Array.elem c [ '(', '{', '\'', '"', '-' ]
            Nothing -> true
        postOk j = j >= len || case at j of
            Just c -> isSpace c || Array.elem c [ '-', '.', ',', ':', '!', '?', ';', '\'', '"', ')', '}', '[' ]
            Nothing -> true
        notSpaceAt j = case at j of
            Just c -> not $ isSpace c
            Nothing -> false

        indexFrom from pred = if from >= len then Nothing else Array.find pred $ Array.range from (len - 1)
        slice from to = Array.slice from to chars


formatOf :: Char -> Maybe Format
formatOf = case _ of
    '*' -> Just Bold
    '/' -> Just Emphasis
    '_' -> Just Underline
    '+' -> Just Strikethrough
    '=' -> Just Verbatim
    '~' -> Just $ Code $ ProgrammingLanguage ""
    _ -> Nothing


-- | The content of `=verbatim=` and `~code~` is taken as it is
literal :: Char -> Boolean
literal c = c == '=' || c == '~'


isSpace :: Char -> Boolean
isSpace c = c == ' ' || c == '\t' || c == '\n'


sequence :: Array Node -> Node
sequence = case _ of
    [] -> Empty
    [ one ] -> one
    many -> Join Empty many
