module Data.Text.Output.Org.Inline
    ( render
    ) where

{- The tag as the single line of the inline `org-mode` markup, as in the headlines or the property values,
   the opposite of `Data.Text.Input.Org.Inline`:

   - `*bold*`, `/italic/`, `_underline_`, `+strike-through+`, `=verbatim=`, `~code~` (and monospaced);
   - `[[url][description]]`, `[[url]]` when the description is the same as the url;
   - `^{superscript}`, `_{subscript}`;
   - timestamps as `org` timestamps;
   - the line breaks are spaces;
   - the formats which `org` has no inline markup for and the blocks are written as their content. -}

import Prelude

import Data.Array as Array
import Data.String (joinWith) as String
import Data.Tuple.Nested ((/\))

import Data.Text.Format (Node(..), Format(..), Url(..), Term(..), Definition(..), TermAndDefinition(..), timestampToOrgString)


render :: Node -> String
render = case _ of
    Empty -> ""
    Plain str -> str
    Newline -> " "
    Format format inner -> renderFormat format inner
    Align _ inner -> render inner
    Split a b -> render a <> " " <> render b
    Pair a b -> render a <> render b
    Join sep tags -> String.joinWith (render sep) $ render <$> tags
    Wrap start end inner -> render start <> render inner <> render end
    Para tags -> spaced tags
    Nest _ tags -> spaced tags
    Image _ (Url url) -> "[[" <> url <> "]]"
    List _ header items -> spaced $ (if header == Empty then [] else [ header ]) <> items
    DefList defs -> spaced $ (\(TAndD (Term term /\ Definition def)) -> Pair term $ Pair (Plain ": ") def) <$> defs
    Table headers rows -> spaced $ Array.concat $ Array.cons headers rows
    WithId _ _ inner -> render inner
    WithClass _ _ inner -> render inner
    Hr -> ""
    Newpage -> ""
    Pagebreak _ -> ""
    Custom _ _ inner -> render inner
    Stamp timestamp -> timestampToOrgString timestamp
    where
        spaced tags = String.joinWith " " $ Array.filter (_ /= "") $ render <$> tags


renderFormat :: Format -> Node -> String
renderFormat format inner =
    case format of
        Bold -> wrap "*"
        Emphasis -> wrap "/"
        Underline -> wrap "_"
        Strikethrough -> wrap "+"
        Verbatim -> wrap "="
        Code _ -> wrap "~"
        Monospaced -> wrap "~"
        FixedWidth -> wrap "~"
        Sup -> "^{" <> content <> "}"
        Sub -> "_{" <> content <> "}"
        Link (Url url) ->
            if inner == Plain url || inner == Empty
                then "[[" <> url <> "]]"
                else "[[" <> url <> "][" <> content <> "]]"
        Invisible -> ""
        Comment -> ""
        Define (Term term) -> render term <> ": " <> content
        _ -> content
    where
        content = render inner
        wrap marker = if content == "" then "" else marker <> content <> marker
