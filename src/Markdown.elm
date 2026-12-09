{-
   Fractale - Self-organisation for humans.
   Copyright (C) 2026 Fractale Co

   This file is part of Fractale.

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU Affero General Public License as
   published by the Free Software Foundation, either version 3 of the
   License, or (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU Affero General Public License for more details.

   You should have received a copy of the GNU Affero General Public License
   along with Fractale.  If not, see <http://www.gnu.org/licenses/>.
-}


module Markdown exposing (escapeAmpersandsInHtmlBlocks, frac6Parser, parseMarkdown, processOutsideCodeBlocks, renderMarkdown, setMdCheckbox)

import Fractale.Routing exposing (FractalBaseRoute(..), toLink)
import Generated.Route as Route exposing (toHref)
import Html exposing (Html, a, details, div, i, img, input, label, li, ol, span, summary, table, text, u, ul)
import Html.Attributes as Attr exposing (alt, attribute, checked, class, disabled, href, rel, src, target, title, type_)
import Html.Lazy as Lazy
import List.Extra as LE
import Markdown.Block as Block
import Markdown.Html
import Markdown.Parser as Markdown
import Markdown.Renderer exposing (defaultHtmlRenderer)
import Maybe exposing (withDefault)
import Regex
import String exposing (startsWith, toLower)
import Url exposing (percentDecode)
import Utils.String exposing (regexContains, regexFromString, regexfirstMatchLength)


urlRegex : Regex.Regex
urlRegex =
    regexFromString "(^|[^\\w\\[\\`])https?://[À-ÿ\\w\\-\\+\\.\\?\\#/@~&=:%_]+"


userRegex : Regex.Regex
userRegex =
    regexFromString "(^|[^\\w\\[\\`])@[\\w\\-\\.]+\\b"


tensionRegex : Regex.Regex
tensionRegex =
    regexFromString "(^|[^\\w\\[\\`])0x[0-9a-f]+"


{-| The `![alt|800x600](src)` dimension suffix set by the paste capture.
-}
imageDimsRegex : Regex.Regex
imageDimsRegex =
    regexFromString "^(.*)\\|(\\d+)x(\\d+)$"


{-| Match bare '&' that are NOT already part of an HTML entity.
Negative lookahead skips named (&amp;), decimal (&#123;) and lowercase hex (&#x1f;) entities.
Uppercase hex (&#x1F;) is intentionally NOT protected because elm-markdown
rejects it — escaping it to &amp; is safer than letting the parser crash.
-}
ampersandRegex : Regex.Regex
ampersandRegex =
    regexFromString "&(?![a-zA-Z]+;|#[0-9]+;|#x[0-9a-f]+;)"


{-| Match a single-line inline code span (`code`, ``co`de``).
-}
inlineCodeRegex : Regex.Regex
inlineCodeRegex =
    regexFromString "(`+)[^`\n][^\n]*?\\1(?!`)"


{-| Code fence delimiter line (\`\`\` or ~~~).
-}
fenceRegex : Regex.Regex
fenceRegex =
    regexFromString "^\\s*(```|~~~)"


{-| Open/close tags of the block-level elements that elm-markdown parses as HTML blocks.
-}
htmlBlockOpenRegex : Regex.Regex
htmlBlockOpenRegex =
    regexFromString "^\\s*<(details|div)\\b"


htmlBlockCloseRegex : Regex.Regex
htmlBlockCloseRegex =
    regexFromString "</(details|div)>"


{-| Placeholder standing for the n-th inline code span in `transformOutsideInlineCode`.
-}
codePlaceholderRegex : Regex.Regex
codePlaceholderRegex =
    regexFromString "\u{E000}(\\d+)\u{E000}"


{-| Private-use chars standing for '&' and '<' in code (spans and fences) inside HTML blocks,
where elm-markdown's HTML scanner would read them. Restored by `restoreCode` at render.
-}
ampSentinel : String
ampSentinel =
    "\u{E001}"


ltSentinel : String
ltSentinel =
    "\u{E002}"


encodeCode : String -> String
encodeCode s =
    s |> String.replace "&" ampSentinel |> String.replace "<" ltSentinel


restoreCode : String -> String
restoreCode s =
    s |> String.replace ampSentinel "&" |> String.replace ltSentinel "<"


{-| Match `[label](url){attr="value" ...}` links with an attribute block.
-}
linkAttrRegex : Regex.Regex
linkAttrRegex =
    regexFromString "\\[([^\\[\\]]*)\\]\\(([^()\\s]*)\\)\\{([^{}]*)\\}"


attrRegex : Regex.Regex
attrRegex =
    regexFromString "([a-zA-Z_-]+)\\s*=\\s*\"([^\"]*)\""


{-| Renderer configuration. `fileServerUrl` is prepended to relative
`/file/<id>` image targets; empty string means no rewrite.
-}
type alias RendererConfig =
    { style : String
    , recursive : Bool
    , fileServerUrl : String
    }


{-| Testable version of the markdown pipeline: preprocess + parse + render.
Returns Ok on success, Err with the error string on failure.
-}
parseMarkdown : String -> Result String (List (Html msg))
parseMarkdown content =
    content
        |> frac6Parser
        |> Markdown.parse
        |> Result.mapError deadEndsToString
        |> Result.andThen
            (\ast -> Markdown.Renderer.render (frac6Renderer { style = "", recursive = True, fileServerUrl = "" }) ast)


renderMarkdown : String -> String -> String -> Html msg
renderMarkdown fileServerUrl style content =
    Lazy.lazy3 renderMarkdown_ fileServerUrl style content


renderMarkdown_ : String -> String -> String -> Html msg
renderMarkdown_ fileServerUrl style content =
    case
        content
            |> frac6Parser
            |> Markdown.parse
            |> Result.mapError deadEndsToString
            |> Result.andThen
                (\ast ->
                    let
                        recursive =
                            not (style |> String.split " " |> List.member "f6-error")
                    in
                    Markdown.Renderer.render (frac6Renderer { style = style, recursive = recursive, fileServerUrl = fileServerUrl }) ast
                )
    of
        Ok rendered ->
            div [ class ("content markdown-body " ++ style) ] rendered

        Err errors ->
            text errors


renderMdDefault : String -> String -> String -> Html msg
renderMdDefault fileServerUrl style content =
    case
        content
            |> Markdown.parse
            |> Result.mapError deadEndsToString
            |> Result.andThen
                (\ast ->
                    Markdown.Renderer.render (frac6Renderer { style = style, recursive = False, fileServerUrl = fileServerUrl }) ast
                )
    of
        Ok rendered ->
            span [ class ("content markdown-body fix-inline " ++ style) ] rendered

        Err errors ->
            text errors


deadEndsToString deadEnds =
    deadEnds
        |> List.map Markdown.deadEndToString
        |> String.join "\n"


{-| Split the `![alt|800x600](src)` dimension suffix set by the paste capture:
width/height attributes reserve the image box before it is downloaded.
Anything unparseable keeps the alt as-is and falls back to the CSS placeholder.
-}
splitImageDims : String -> ( String, List (Html.Attribute msg) )
splitImageDims altText =
    case Regex.find imageDimsRegex altText |> List.head |> Maybe.map .submatches of
        Just [ Just a, Just w, Just h ] ->
            ( a, [ Attr.width (withDefault 0 (String.toInt w)), Attr.height (withDefault 0 (String.toInt h)) ] )

        _ ->
            ( altText, [] )


frac6Renderer : RendererConfig -> Markdown.Renderer.Renderer (Html msg)
frac6Renderer config =
    -- see https://github.com/dillonkearns/elm-markdown/blob/master/README.md
    -- for default markdown renderer details
    { defaultHtmlRenderer
        | codeSpan = restoreCode >> defaultHtmlRenderer.codeSpan
        , codeBlock = \cb -> defaultHtmlRenderer.codeBlock { cb | body = restoreCode cb.body }
        , image =
            -- Prefix relative `/file/<id>` paths with the file server URL
            -- so attachments render against the file server, not the app domain.
            \imageInfo ->
                let
                    resolvedSrc =
                        if config.fileServerUrl /= "" && startsWith "/file/" imageInfo.src then
                            config.fileServerUrl ++ imageInfo.src

                        else
                            imageInfo.src

                    ( altText, dimAttrs ) =
                        splitImageDims imageInfo.alt

                    baseAttrs =
                        src resolvedSrc :: alt altText :: dimAttrs
                in
                case imageInfo.title of
                    Just t ->
                        img (title t :: baseAttrs) []

                    Nothing ->
                        img baseAttrs []
        , link =
            -- Differential external and internal link
            \link content ->
                case link.title of
                    Just t ->
                        a (title t :: linkAttrs link.destination) content

                    Nothing ->
                        a (linkAttrs link.destination) content
        , orderedList =
            \startingIndex items ->
                ol
                    [ Attr.start startingIndex ]
                    (items
                        |> List.map
                            (\itemBlocks ->
                                li [] itemBlocks
                            )
                    )
        , unorderedList =
            \items ->
                ul []
                    (items
                        |> List.map
                            (\item ->
                                case item of
                                    Block.ListItem task children ->
                                        let
                                            checkbox =
                                                case task of
                                                    Block.NoTask ->
                                                        Nothing

                                                    Block.IncompleteTask ->
                                                        Just <|
                                                            label []
                                                                [ input
                                                                    [ type_ "checkbox"
                                                                    , checked False
                                                                    , class "checkbox_readonly"

                                                                    --, disabled True
                                                                    ]
                                                                    []
                                                                ]

                                                    Block.CompletedTask ->
                                                        Just <|
                                                            label []
                                                                [ input
                                                                    [ type_ "checkbox"
                                                                    , checked True
                                                                    , class "checkbox_readonly"
                                                                    ]
                                                                    []
                                                                ]
                                        in
                                        case checkbox of
                                            Just cb ->
                                                li [ class "is-checkbox" ] [ cb, div [] children ]

                                            Nothing ->
                                                li [] children
                            )
                    )
        , table = \x -> div [ class "table-container" ] [ table [] x ]
        , text =
            \t ->
                if config.recursive then
                    mardownRoutine
                        config
                        ( urlRegex, autoLink )
                        [ ( userRegex, userLink )
                        , ( tensionRegex, tensionLink )

                        --, ( "\\bo/[0-9a-zA-Z\\-_\]+", circleLink )
                        ]
                        t

                else
                    text t
        , html =
            -- Html tag supported in the text
            Markdown.Html.oneOf
                [ Markdown.Html.tag "i"
                    (\cls content ->
                        span [] ([ i [ class cls ] [] ] ++ content)
                    )
                    |> Markdown.Html.withAttribute "class"

                -- @DEBUG p/inline issue, see https://github.com/dillonkearns/elm-markdown/issues/50
                -- Add Tag: primary, success, info, link, warning, danger.
                -- Add tag: sub, sup, tiny, small, medium, large, huge
                --
                , Markdown.Html.tag "u"
                    (\cls content ->
                        u [ class (withDefault "" cls) ] content
                    )
                    |> Markdown.Html.withOptionalAttribute "class"
                , Markdown.Html.tag "span"
                    (\cls content ->
                        span [ class (withDefault "" cls) ] content
                    )
                    |> Markdown.Html.withOptionalAttribute "class"
                , Markdown.Html.tag "div"
                    (\cls content ->
                        div [ class (withDefault "" cls) ] content
                    )
                    |> Markdown.Html.withOptionalAttribute "class"
                , Markdown.Html.tag "details"
                    (\content ->
                        details [ class "md-details" ] content
                    )
                , Markdown.Html.tag "summary"
                    (\content ->
                        summary [] content
                    )

                -- Produced by expandLinkAttributes: [label](url){target="_blank" ...}
                , Markdown.Html.tag "a"
                    (\dest target_ title_ cls content ->
                        a
                            (linkAttrs dest
                                ++ List.filterMap identity
                                    [ Maybe.map target target_, Maybe.map title title_, Maybe.map class cls ]
                            )
                            content
                    )
                    |> Markdown.Html.withAttribute "href"
                    |> Markdown.Html.withOptionalAttribute "target"
                    |> Markdown.Html.withOptionalAttribute "title"
                    |> Markdown.Html.withOptionalAttribute "class"
                ]
    }


{-| Internal links get the app style, external ones open in a new tab.
-}
linkAttrs : String -> List (Html.Attribute msg)
linkAttrs destination =
    let
        lk =
            toLower destination
    in
    if
        not (startsWith "https://fractale.co" lk || startsWith "http://fractale.co" lk)
            && (startsWith "https://" lk || startsWith "http://" lk)
    then
        [ href destination, target "_blank", rel "noopener" ]

    else
        [ href destination, class "is-link" ]


mardownRoutine : RendererConfig -> ( Regex.Regex, Regex.Match -> String -> String ) -> List ( Regex.Regex, Regex.Match -> String -> String ) -> String -> Html msg
mardownRoutine config rep next_replacers content =
    let
        reg =
            Tuple.first rep

        replacer =
            Tuple.second rep

        matches =
            Regex.find reg content
    in
    -- Split on the regex (and append the regex replacer)
    Regex.split reg content
        |> List.indexedMap
            (\i next_content ->
                [ case LE.uncons next_replacers of
                    Just ( next_replacer, rest_replacers ) ->
                        -- Keep going the regex matching on that part
                        mardownRoutine config next_replacer rest_replacers next_content

                    Nothing ->
                        -- No more regex replacer
                        text next_content
                ]
                    ++ (case LE.getAt i matches of
                            Just match ->
                                -- regex replacement
                                let
                                    reg_replacement =
                                        replacer match content
                                in
                                -- Fix because left space are ignored  in renderMdDefault...
                                -- Needed for regex that do not support word boundary (\b).
                                -- Word boundary based regex at the start of string was removed in favor of a sub-reg match
                                -- bacause of space inconsistence... (splited but present on match.)
                                if String.left 1 reg_replacement == " " then
                                    [ text " ", renderMdDefault config.fileServerUrl config.style (String.dropLeft 1 reg_replacement) ]

                                else
                                    [ renderMdDefault config.fileServerUrl config.style reg_replacement ]

                            Nothing ->
                                []
                       )
            )
        |> List.concat
        |> span []



--
-- Replacer routine
--


{-| Preprocess raw markdown before passing it to the elm-markdown parser.

escapeAmpersandsInHtmlBlocks runs first on the FULL content (it has its own
code-fence tracking) because elm-markdown's HTML block parser scans content
inside <details>/<div> — including code fences — before identifying markdown
structures. A bare '&' anywhere inside an HTML block will crash the parser.

The remaining transformations (escapeLinks, forced line breaks, link attributes) are
wrapped in processOutsideCodeBlocks so they don't modify code (fences and inline spans).

-}
frac6Parser : String -> String
frac6Parser content =
    content
        -- Escape bare '&' inside HTML block tags (<details>, <div>)
        -- so the elm-markdown HTML parser doesn't choke on them
        -- (e.g. URLs with &param=value would produce "No entity named …" errors).
        -- Must run on the full content including code fences (see docstring).
        |> escapeAmpersandsInHtmlBlocks
        -- Apply the remaining transformations only outside code fences
        |> processOutsideCodeBlocks
            (\segment ->
                segment
                    |> escapeInvalidHtmlBlocks content
                    -- Escape "_" in link to give the priority to autolink
                    |> escapeLinks
                    -- Force line break (except for Table rows starting with |)
                    |> Regex.replace (regexFromString "\n[^\n|]") (\m -> "  " ++ m.match)
                    -- Rewrite links carrying an attribute block into inline <a> tags
                    |> expandLinkAttributes
            )


autoLink : Regex.Match -> String -> String
autoLink m full =
    let
        match =
            m.match

        ( parts, right ) =
            if List.member (String.right 1 match) [ ".", "," ] then
                ( String.dropRight 1 match, String.right 1 match )

            else
                ( match, "" )

        ( left, link ) =
            if String.left 1 parts /= "h" then
                ( String.left 1 parts, String.dropLeft 1 parts )

            else
                ( " ", parts )

        decodedLink =
            percentDecode link |> withDefault link
    in
    if String.slice (m.index - 2) m.index full == "](" then
        match

    else
        left
            ++ "["
            ++ decodedLink
            ++ "]"
            ++ "("
            ++ decodedLink
            ++ ")"
            ++ right


userLink : Regex.Match -> String -> String
userLink m full =
    let
        match =
            m.match

        ( parts, right ) =
            if List.member (String.right 1 match) [ ".", "-" ] then
                ( String.dropRight 1 match, String.right 1 match )

            else
                ( match, "" )

        ( left, username ) =
            if String.left 1 parts /= "@" then
                ( String.left 1 parts, String.dropLeft 1 parts )

            else
                ( " ", parts )
    in
    left
        ++ "["
        ++ username
        ++ "]"
        ++ "("
        ++ toLink UsersBaseUri (String.dropLeft 1 username) []
        ++ ")"
        ++ right


tensionLink : Regex.Match -> String -> String
tensionLink m full =
    let
        match =
            m.match

        ( left, tid ) =
            if String.left 1 match /= "0" then
                ( String.left 1 match, String.dropLeft 1 match )

            else
                ( " ", match )
    in
    left
        ++ "["
        ++ tid
        ++ "]"
        ++ "("
        ++ (Route.Tension_Dynamic_Dynamic { param1 = "", param2 = tid } |> toHref)
        ++ ")"


circleLink : Regex.Match -> String -> String
circleLink m full =
    let
        match =
            m.match

        ( left, tid ) =
            if String.left 1 match /= "o" then
                ( String.left 1 match, String.dropLeft 1 match )

            else
                ( " ", match )
    in
    left
        ++ "["
        ++ tid
        ++ "]"
        ++ "("
        -- TODO: split on / to know which route to use
        --++ (Route.Org { param1 = "", param2 = tid } |> toHref)
        ++ ")"



--
-- Parsing
--


{-| Rewrite `[label](url){target="_blank" title="..."}` into an inline <a> tag,
the only way to carry extra attributes through the markdown renderer.
Only target/title/class/rel are kept; links without any of them are left as-is.
-}
expandLinkAttributes : String -> String
expandLinkAttributes input =
    Regex.replace linkAttrRegex
        (\m ->
            case m.submatches of
                [ Just label, Just dest, Just attrs ] ->
                    let
                        kept =
                            Regex.find attrRegex attrs
                                |> List.filterMap
                                    (\a_ ->
                                        case a_.submatches of
                                            [ Just k, Just v ] ->
                                                if List.member (toLower k) [ "target", "title", "class", "rel" ] then
                                                    Just (toLower k ++ "=\"" ++ v ++ "\"")

                                                else
                                                    Nothing

                                            _ ->
                                                Nothing
                                    )
                    in
                    if List.isEmpty kept then
                        m.match

                    else
                        -- Undo escapeLinks inside the href, it would show up literally
                        "<a href=\""
                            ++ String.replace "\\_" "_" dest
                            ++ "\" "
                            ++ String.join " " kept
                            ++ ">"
                            ++ label
                            ++ "</a>"

                _ ->
                    m.match
        )
        input


{-| Escape \_ in link !
-}
escapeLinks : String -> String
escapeLinks input =
    let
        escapeUnderscores url =
            String.replace "_" "\\_" url

        replaceUnderscores url text =
            String.replace url (escapeUnderscores url) text
    in
    input
        |> Regex.find urlRegex
        |> List.foldl (\match acc -> replaceUnderscores match.match acc) input


{-| elm-markdown parses any line-start `<name` as an HTML block and fails on what it can't parse
(`<NOTE : x>`, `<a b>`, unclosed `<NOTE>`). Escape those to `&lt;` so they render as text.
The closing tag is looked up in `full`, as `content` may be a segment split at code fences.
-}
escapeInvalidHtmlBlocks : String -> String -> String
escapeInvalidHtmlBlocks full content =
    Regex.replace lineTagRegex
        (\m ->
            case m.submatches of
                [ _, _, Just name ] ->
                    let
                        tagStart =
                            String.length m.match - String.length name - 1

                        rest =
                            String.dropLeft (m.index + tagStart) content
                    in
                    if Regex.contains validTagRegex rest && String.contains ("</" ++ name) full then
                        m.match

                    else
                        String.left tagStart m.match ++ "&lt;" ++ name

                _ ->
                    m.match
        )
        content


{-| `<name` at line start, after up to 3 spaces of indent and optional list/quote markers.
-}
lineTagRegex : Regex.Regex
lineTagRegex =
    regexFromString "(^|\\n)((?: {0,3}(?:[-*+>]|\\d+[.)])[ \\t]+)* {0,3})<([A-Za-z][\\w-]*)(?=[\\s/>]|$)"


{-| An open tag elm-markdown accepts: every attribute has a value.
-}
validTagRegex : Regex.Regex
validTagRegex =
    regexFromString "^<[A-Za-z][\\w-]*(?:\\s+[A-Za-z_:][\\w.:-]*\\s*=\\s*(?:\"[^\"]*\"|'[^']*'|[^\\s\"'=<>`]+))*\\s*/?>"


{-| Apply a transformation only to content outside code: fenced blocks (\`\`\` or ~~~)
and inline code spans are passed through unchanged. This prevents the
preprocessor from mangling code examples that contain HTML tags, URLs, etc.
-}
processOutsideCodeBlocks : (String -> String) -> String -> String
processOutsideCodeBlocks transform content =
    let
        -- Walk lines, toggling inFence on each fence delimiter.
        -- Accumulate (isCode, lines) segments that are later joined back.
        folder line ( inFence, currentLines, acc ) =
            if Regex.contains fenceRegex line then
                if inFence then
                    -- Closing fence: finish the code segment (include this fence line)
                    ( False, [], acc ++ [ ( True, List.reverse (line :: currentLines) ) ] )

                else
                    -- Opening fence: flush the preceding non-code segment, start code
                    ( True, [ line ], acc ++ [ ( False, List.reverse currentLines ) ] )

            else
                ( inFence, line :: currentLines, acc )

        ( finalInFence, finalLines, segments ) =
            List.foldl folder ( False, [], [] ) (String.lines content)

        allSegments =
            segments ++ [ ( finalInFence, List.reverse finalLines ) ]
    in
    allSegments
        |> List.filterMap
            (\( isCode, segLines ) ->
                if List.isEmpty segLines then
                    -- Drop empty segments to avoid spurious newlines at boundaries
                    Nothing

                else if isCode then
                    Just (String.join "\n" segLines)

                else
                    Just (transformOutsideInlineCode transform (String.join "\n" segLines))
            )
        |> String.join "\n"


{-| Apply a transformation outside inline code spans, swapped for placeholders meanwhile.
-}
transformOutsideInlineCode : (String -> String) -> String -> String
transformOutsideInlineCode transform content =
    let
        spans =
            Regex.find inlineCodeRegex content |> List.map .match
    in
    content
        |> Regex.replace inlineCodeRegex (\m -> "\u{E000}" ++ String.fromInt m.number ++ "\u{E000}")
        |> transform
        |> Regex.replace codePlaceholderRegex
            (\m ->
                m.submatches
                    |> List.head
                    |> Maybe.andThen identity
                    |> Maybe.andThen String.toInt
                    |> Maybe.andThen (\n -> LE.getAt (n - 1) spans)
                    |> withDefault m.match
            )


{-| Escape bare '&' to '&amp;' but only on lines that sit inside an HTML
block element (<details> or <div>). This is needed because elm-markdown's
HTML block parser requires proper entity encoding — a bare '&' followed by
letters (like in ?a=1&bar=2) is rejected as an invalid entity reference.

Lines outside HTML blocks are left untouched since the regular markdown
parser accepts bare '&' without issue.

This function tracks fenced code blocks (\`\`\` / ~~~) so that:

  - <details> tags inside a code fence do NOT change the HTML depth
  - '&' and '<' in code (fences and inline spans) inside an HTML block are swapped
    for sentinels, because elm-markdown's HTML scanner reads them before identifying
    the code. The renderer restores them.

-}
escapeAmpersandsInHtmlBlocks : String -> String
escapeAmpersandsInHtmlBlocks content =
    let
        folder line ( depth, inFence, result ) =
            let
                -- Toggle fence state on fence delimiters
                isFence =
                    Regex.contains fenceRegex line

                newInFence =
                    if isFence then
                        not inFence

                    else
                        inFence

                -- Only count HTML open/close tags when outside code fences,
                -- so that <details> appearing in code examples doesn't alter depth
                opens =
                    if not inFence && not newInFence && Regex.contains htmlBlockOpenRegex line then
                        1

                    else
                        0

                closes =
                    if not inFence && not newInFence && Regex.contains htmlBlockCloseRegex line then
                        1

                    else
                        0

                -- Inside (or entering) an HTML block: code gets sentinels, other '&' get escaped
                processedLine =
                    if depth + opens > 0 then
                        if inFence || newInFence then
                            encodeCode line

                        else
                            line
                                |> Regex.replace inlineCodeRegex (.match >> encodeCode)
                                |> Regex.replace ampersandRegex (\_ -> "&amp;")

                    else
                        line

                newDepth =
                    max 0 (depth + opens - closes)
            in
            ( newDepth, newInFence, result ++ [ processedLine ] )

        ( _, _, processedLines ) =
            List.foldl folder ( 0, False, [] ) (String.lines content)
    in
    String.join "\n" processedLines


{-| Function to set checkbox at the checkbox posisiont (checkbox count)
-}
setMdCheckbox : { position : Int, isChecked : Bool, cid : String } -> String -> String
setMdCheckbox cb markdown =
    let
        -- Split the markdown into lines
        markdownLines =
            String.lines markdown

        -- Checkbox value based on shouldCheck
        checkboxValue c =
            if cb.isChecked then
                c ++ " [x]"

            else
                c ++ " [ ]"

        -- Function to update the line containing the nth checkbox
        updateLines : List String -> Int -> Int -> List String -> List String
        updateLines remainingLines currentIndex targetIndex updatedLines =
            case remainingLines of
                [] ->
                    updatedLines

                lineContent :: rest ->
                    let
                        cbPattern =
                            "^(\\-|\\*|\\+)\\s+\\[[ x]\\]"

                        -- Trim leading spaces from the line
                        trimmedLine =
                            String.trimLeft lineContent

                        -- Check if this line contains a checkbox
                        updatedLine =
                            if regexContains cbPattern trimmedLine && currentIndex == targetIndex then
                                let
                                    -- Calculate the leading spaces from the line
                                    leadingSpacesCount =
                                        String.length lineContent - String.length trimmedLine

                                    leadingSpaces =
                                        String.left leadingSpacesCount lineContent

                                    match_len =
                                        regexfirstMatchLength cbPattern trimmedLine |> withDefault 0
                                in
                                String.append
                                    leadingSpaces
                                    (String.replace (String.left match_len trimmedLine) (checkboxValue (String.left 1 trimmedLine)) trimmedLine)

                            else
                                lineContent

                        nextUpdatedLines =
                            updatedLines ++ [ updatedLine ]

                        nextIndex =
                            if regexContains cbPattern trimmedLine then
                                currentIndex + 1

                            else
                                currentIndex
                    in
                    updateLines rest nextIndex targetIndex nextUpdatedLines

        -- Update the markdown lines
        updatedMarkdownLines =
            updateLines markdownLines 0 cb.position []
    in
    String.join "\n" updatedMarkdownLines
