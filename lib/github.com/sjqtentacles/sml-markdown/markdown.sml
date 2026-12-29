(* markdown.sml -- CommonMark-subset Markdown -> Html.node tree.

   Two-phase parse, as in the CommonMark appendix "A parsing strategy": the
   lines build a tree of blocks (headings, code blocks, blockquotes, lists,
   thematic breaks, paragraphs), then the text of paragraphs and headings is
   parsed for inline spans (emphasis, strong, code, links, images, autolinks,
   line breaks, backslash escapes).

   Whitespace and punctuation are the ASCII classes; bytes above 127 count as
   letters. *)

structure Markdown :> MARKDOWN =
struct
  structure H = Html

  (* ---------- small string helpers ---------- *)

  fun isBlank c = c = #" " orelse c = #"\t"

  fun isBlankLine s = CharVector.all isBlank s

  fun rtrim s =
    Substring.string (Substring.dropr isBlank (Substring.full s))

  fun ltrim s =
    Substring.string (Substring.dropl isBlank (Substring.full s))

  fun trim s = rtrim (ltrim s)

  fun repeat (n, c) = CharVector.tabulate (n, fn _ => c)

  (* Length of the run of c in s that starts at i. *)
  fun runLength (s, i, c) =
    let
      val n = size s
      fun go j = if j < n andalso String.sub (s, j) = c then go (j + 1) else j - i
    in go i end

  (* "\r\n" and "\r" end lines like "\n"; NUL is replaced by U+FFFD. The line
     ending of the last line does not start another line. *)
  fun splitLines s =
    let
      val n = size s
      fun endsLine c = c = #"\n" orelse c = #"\r"
      fun clean l =
        if CharVector.exists (fn c => c = #"\000") l
        then String.translate
               (fn #"\000" => "\239\191\189" | c => String.str c) l
        else l
      fun go (start, i, acc) =
        if i >= n
        then rev (if start < n
                  then clean (String.extract (s, start, NONE)) :: acc else acc)
        else if endsLine (String.sub (s, i))
        then
          let
            val next =
              if String.sub (s, i) = #"\r" andalso i + 1 < n
                 andalso String.sub (s, i + 1) = #"\n"
              then i + 2 else i + 1
          in go (next, next, clean (String.substring (s, start, i - start)) :: acc) end
        else go (start, i + 1, acc)
    in go (0, 0, []) end

  (* ---------- inline parsing ---------- *)

  (* Join neighbouring text nodes. *)
  fun mergeText nodes =
    let
      fun flush ([], out) = out
        | flush (strs, out) = H.text (String.concat (rev strs)) :: out
      fun go ([], strs, out) = rev (flush (strs, out))
        | go (H.Text s :: rest, strs, out) = go (rest, s :: strs, out)
        | go (node :: rest, strs, out) = go (rest, [], node :: flush (strs, out))
    in go (nodes, [], []) end

  (* The text of an image's alt attribute. *)
  fun plainText nodes =
    String.concat
      (List.map
         (fn H.Text s => s
           | H.Raw _ => ""
           | H.Element { tag = "img", attrs, ... } =>
               (case List.find (fn (k, _) => k = "alt") attrs of
                    SOME (_, v) => v
                  | NONE => "")
           | H.Element { tag = "br", ... } => " "
           | H.Element { children, ... } => plainText children)
         nodes)

  (* URLs that can run script or read local files. Browsers ignore tabs and
     line ends in a URL and controls before it, so they are dropped first. *)
  fun isUnsafeUrl url =
    let
      val u = String.translate
                (fn c => if Char.ord c <= 32 then "" else String.str (Char.toLower c)) url
      fun is pre = String.isPrefix pre u
    in
      is "javascript:" orelse is "vbscript:" orelse is "file:"
      orelse (is "data:"
              andalso not (List.exists is ["data:image/png", "data:image/gif",
                                           "data:image/jpeg", "data:image/webp"]))
    end

  fun safeUrl url = if isUnsafeUrl url then "" else url

  (* Drop the backslash of each escaped punctuation character. *)
  fun unescape s =
    let
      fun go (#"\\" :: c :: rest, acc) =
            if Char.isPunct c then go (rest, c :: acc) else go (c :: rest, #"\\" :: acc)
        | go (c :: rest, acc) = go (rest, c :: acc)
        | go ([], acc) = String.implode (rev acc)
    in go (String.explode s, []) end

  (* Find a closing backtick run of exactly length n, looking from i on.
     Returns the index where it starts. *)
  fun findCodeClose (s, i, n) =
    if i >= size s then NONE
    else if String.sub (s, i) = #"`"
    then
      let val run = runLength (s, i, #"`")
      in if run = n then SOME i else findCodeClose (s, i + run, n) end
    else findCodeClose (s, i + 1, n)

  (* Normalize code span content: line ends become spaces, then one leading and
     one trailing space go if the content is not all spaces. *)
  fun codeSpanText raw =
    let val s = String.map (fn #"\n" => #" " | c => c) raw
    in
      if size s >= 2
         andalso String.sub (s, 0) = #" "
         andalso String.sub (s, size s - 1) = #" "
         andalso not (CharVector.all (fn c => c = #" ") s)
      then String.substring (s, 1, size s - 2)
      else s
    end

  (* Parse "(destination "title")" at i, just after the "]" of a link or an
     image. Returns (url, title, index after the ")"). *)
  fun linkTail (s, i) =
    let
      val n = size s
      fun at (j, c) = j < n andalso String.sub (s, j) = c
      fun isSpace c = isBlank c orelse c = #"\n"
      fun skip j = if j < n andalso isSpace (String.sub (s, j)) then skip (j + 1) else j
      fun slice (a, b) = unescape (String.substring (s, a, b - a))

      (* Index of the first unescaped `close` from j on; `bad` may not occur
         before it. *)
      fun until (j, close, bad) =
        if j >= n then NONE
        else
          let val c = String.sub (s, j)
          in
            if c = close then SOME j
            else if bad c then NONE
            else if c = #"\\" andalso j + 1 < n
                    andalso Char.isPunct (String.sub (s, j + 1))
            then until (j + 2, close, bad)
            else until (j + 1, close, bad)
          end

      (* End of a destination without angle brackets: parentheses balance. *)
      fun bare (j, depth) =
        if j >= n then NONE
        else
          let val c = String.sub (s, j)
          in
            if c = #"\\" andalso j + 1 < n andalso Char.isPunct (String.sub (s, j + 1))
            then bare (j + 2, depth)
            else if c = #"(" then bare (j + 1, depth + 1)
            else if c = #")" then
              if depth = 0 then SOME j else bare (j + 1, depth - 1)
            else if c = #" " orelse Char.isCntrl c
            then if depth = 0 then SOME j else NONE
            else bare (j + 1, depth)
          end

      fun close (url, title, j) = if at (j, #")") then SOME (url, title, j + 1) else NONE

      fun titleFrom (url, j) =
        let
          fun quoted (c, bad) =
            case until (j + 1, c, bad) of
                NONE => NONE
              | SOME k => close (url, slice (j + 1, k), skip (k + 1))
        in
          if at (j, #"\"") then quoted (#"\"", fn _ => false)
          else if at (j, #"'") then quoted (#"'", fn _ => false)
          else if at (j, #"(") then quoted (#")", fn c => c = #"(")
          else NONE
        end

      fun afterDest (url, j) =
        let val k = skip j
        in case close (url, "", k) of
               SOME r => SOME r
             | NONE => if k > j then titleFrom (url, k) else NONE
        end
    in
      if not (at (i, #"(")) then NONE
      else
        let val d = skip (i + 1)
        in
          if at (d, #"<")
          then
            case until (d + 1, #">", fn c => c = #"<" orelse c = #"\n") of
                NONE => NONE
              | SOME e => afterDest (slice (d + 1, e), e + 1)
          else
            case bare (d, 0) of
                NONE => NONE
              | SOME e => afterDest (slice (d, e), e)
        end
    end

  fun isUrlScheme cs =
    (* crude: scheme chars then ':' *)
    let
      fun go [] = false
        | go (#":" :: _) = true
        | go (x :: xs) =
            (Char.isAlphaNum x orelse x = #"+" orelse x = #"-" orelse x = #".")
            andalso go xs
    in case cs of (x :: _) => Char.isAlpha x andalso go cs | [] => false end

  (* Autolink <scheme:...> whose "<" is at i: (url, index after the ">"). *)
  fun autolink (s, i) =
    let
      val n = size s
      fun go j =
        if j >= n then NONE
        else
          let val c = String.sub (s, j)
          in
            if c = #">" then
              let val url = String.substring (s, i + 1, j - i - 1)
              in if isUrlScheme (String.explode url) then SOME (url, j + 1) else NONE end
            else if c = #" " orelse c = #"<" orelse Char.isCntrl c then NONE
            else go (j + 1)
          end
    in go (i + 1) end

  (* A run of "*" or "_", and whether it may open and close emphasis. *)
  type run = { ch : char, len : int, opens : bool, closes : bool }

  datatype token = Node of H.node | Run of run

  (* The run of `ch` at i, classified by the left- and right-flanking rules
     (CommonMark 6.2). *)
  fun delimRun (s, i, ch) =
    let
      val len = runLength (s, i, ch)
      val prev = if i = 0 then #" " else String.sub (s, i - 1)
      val after = if i + len >= size s then #" " else String.sub (s, i + len)
      val left = not (Char.isSpace after)
                 andalso (not (Char.isPunct after)
                          orelse Char.isSpace prev orelse Char.isPunct prev)
      val right = not (Char.isSpace prev)
                  andalso (not (Char.isPunct prev)
                           orelse Char.isSpace after orelse Char.isPunct after)
    in
      if ch = #"_"
      then { ch = ch, len = len
           , opens = left andalso (not right orelse Char.isPunct prev)
           , closes = right andalso (not left orelse Char.isPunct after) }
      else { ch = ch, len = len, opens = left, closes = right }
    end

  (* Resolve emphasis with the delimiter stack. A stack entry is an opening
     run, the number of its characters not used yet, and the nodes before it
     (in reverse); `cur` is the nodes since the top entry (in reverse). *)
  fun resolve tokens =
    let
      fun literal ({ ch, ... } : run, left) = H.text (repeat (left, ch))

      (* Give up on the entries: their runs are plain text. *)
      fun unwind (cur, entries) =
        List.concat
          (cur :: List.map (fn (r, left, prev) => literal (r, left) :: prev) entries)

      fun matches (opener : run, closer : run) =
        #ch opener = #ch closer
        andalso not ((#closes opener orelse #opens closer)
                     andalso (#len opener + #len closer) mod 3 = 0
                     andalso #len opener mod 3 <> 0)

      fun find (_, [], _) = NONE
        | find (closer, (e as (r, _, _)) :: below, above) =
            if matches (r, closer) then SOME (rev above, e, below)
            else find (closer, below, e :: above)

      fun go ([], cur, stack) = mergeText (rev (unwind (cur, stack)))
        | go (Node x :: rest, cur, stack) = go (rest, x :: cur, stack)
        | go (Run r :: rest, cur, stack) = run (r, #len r, rest, cur, stack)

      and run (r, 0, rest, cur, stack) = go (rest, cur, stack)
        | run (r, left, rest, cur, stack) =
            (case if #closes r then find (r, stack, []) else NONE of
                 SOME (above, (opener, avail, prev), below) =>
                   let
                     val strong = left >= 2 andalso avail >= 2
                     val used = if strong then 2 else 1
                     val node = H.el (if strong then "strong" else "em") []
                                  (mergeText (rev (unwind (cur, above))))
                   in
                     if avail = used
                     then run (r, left - used, rest, node :: prev, below)
                     else run (r, left - used, rest, [node],
                               (opener, avail - used, prev) :: below)
                   end
               | NONE =>
                   if #opens r
                   then go (rest, [], (r, left, cur) :: stack)
                   else go (rest, literal (r, left) :: cur, stack))
    in
      go (tokens, [], [])
    end

  (* An unmatched "[" or "![" and the tokens before it (in reverse). A link may
     not contain a link, so a "[" before a finished link is not active. *)
  type bracket = { image : bool, active : bool, prev : token list }

  (* Parse inline content into Html.node list. *)
  fun inline s =
    let
      val n = size s
      fun text str = Node (H.text str)
      fun mark ({ image, ... } : bracket) = text (if image then "![" else "[")

      fun isPlain c =
        case c of
            #"\\" => false | #"`" => false | #"!" => false | #"[" => false
          | #"]" => false | #"<" => false | #"*" => false | #"_" => false
          | #"\n" => false | _ => true
      fun plainEnd i = if i < n andalso isPlain (String.sub (s, i)) then plainEnd (i + 1) else i

      (* `cur` is the tokens since the innermost open bracket, in reverse. *)
      fun go (i, cur, open_) =
        if i >= n
        then resolve (rev (List.concat
               (cur :: List.map (fn b => mark b :: #prev b) open_)))
        else
          let
            val c = String.sub (s, i)
            fun literal () = go (i + 1, text (String.str c) :: cur, open_)
            fun bracket image =
              go (i + (if image then 2 else 1), [],
                  { image = image, active = true, prev = cur } :: open_)
          in
            case c of
                #"\\" =>
                  if i + 1 < n andalso String.sub (s, i + 1) = #"\n"
                  then go (i + 2, Node (H.void "br" []) :: cur, open_)
                  else if i + 1 < n andalso Char.isPunct (String.sub (s, i + 1))
                  then go (i + 2, text (String.str (String.sub (s, i + 1))) :: cur, open_)
                  else literal ()
              | #"\n" => go (i + 1, text " " :: cur, open_)
              | #"`" =>
                  let val len = runLength (s, i, #"`")
                  in case findCodeClose (s, i + len, len) of
                         SOME j =>
                           let
                             val inner = String.substring (s, i + len, j - i - len)
                             val node = H.el "code" [] [H.text (codeSpanText inner)]
                           in go (j + len, Node node :: cur, open_) end
                       | NONE => go (i + len, text (repeat (len, #"`")) :: cur, open_)
                  end
              | #"!" =>
                  if i + 1 < n andalso String.sub (s, i + 1) = #"["
                  then bracket true else literal ()
              | #"[" => bracket false
              | #"]" => closeBracket (i, cur, open_)
              | #"<" =>
                  (case autolink (s, i) of
                       SOME (url, j) =>
                         go (j, Node (H.el "a" [("href", safeUrl url)] [H.text url]) :: cur,
                             open_)
                     | NONE => literal ())
              | #"*" => delimiters (i, c, cur, open_)
              | #"_" => delimiters (i, c, cur, open_)
              | _ =>
                  let
                    val j = plainEnd i
                    val str = String.substring (s, i, j - i)
                  in
                    (* Spaces before a line end go; two or more make it a hard
                       break. *)
                    if j < n andalso String.sub (s, j) = #"\n"
                    then
                      let
                        val node =
                          if String.isSuffix "  " str then H.void "br" [] else H.text " "
                      in go (j + 1, Node node :: text (rtrim str) :: cur, open_) end
                    else go (j, text str :: cur, open_)
                  end
          end

      and delimiters (i, c, cur, open_) =
            let val r = delimRun (s, i, c)
            in go (i + #len r, Run r :: cur, open_) end

      and closeBracket (i, cur, []) = go (i + 1, text "]" :: cur, [])
        | closeBracket (i, cur, (b as { image, active, prev }) :: outer) =
            (case if active then linkTail (s, i + 1) else NONE of
                 NONE => go (i + 1, text "]" :: cur @ (mark b :: prev), outer)
               | SOME (url, title, j) =>
                   let
                     val inner = resolve (rev cur)
                     val titleAttr = if title = "" then [] else [("title", title)]
                     val node =
                       if image
                       then H.void "img" (("src", safeUrl url) :: ("alt", plainText inner)
                                          :: titleAttr)
                       else H.el "a" (("href", safeUrl url) :: titleAttr) inner
                     fun deactivate (b : bracket) =
                       if #image b then b
                       else { image = false, active = false, prev = #prev b }
                   in
                     go (j, Node node :: prev,
                         if image then outer else List.map deactivate outer)
                   end)
    in
      go (0, [], [])
    end

  (* ---------- block parsing ---------- *)

  (* The rest of a line and the column it starts at. Tabs go to the next
     multiple of 4, so what a tab is worth depends on the column. *)
  type line = int * string

  (* Width in columns of the leading spaces and tabs. *)
  fun indentOf ((col, s) : line) =
    let
      val n = size s
      fun go (i, c) =
        if i >= n then c - col
        else case String.sub (s, i) of
                 #" " => go (i + 1, c + 1)
               | #"\t" => go (i + 1, c + 4 - c mod 4)
               | _ => c - col
    in go (0, col) end

  (* Drop up to `want` columns of leading spaces and tabs. A tab that is only
     partly dropped leaves spaces. *)
  fun dropCols (want, (col, s) : line) : line =
    let
      val n = size s
      fun go (i, c, left) =
        if left = 0 orelse i >= n then (c, String.extract (s, i, NONE))
        else case String.sub (s, i) of
                 #" " => go (i + 1, c + 1, left - 1)
               | #"\t" =>
                   let val w = 4 - c mod 4
                   in if w <= left then go (i + 1, c + w, left - w)
                      else (c + left,
                            repeat (w - left, #" ") ^ String.extract (s, i + 1, NONE))
                   end
               | _ => (c, String.extract (s, i, NONE))
    in go (0, col, want) end

  (* Drop k characters that are not tabs. *)
  fun dropChars (k, (col, s) : line) : line = (col + k, String.extract (s, k, NONE))

  (* The tests below take the text of a line without its indentation. *)

  (* Three or more of the same marker, with only spaces and tabs between. *)
  fun isThematicBreak t =
    let
      fun allOf c =
        CharVector.all (fn x => x = c orelse isBlank x) t
        andalso CharVector.foldl (fn (x, k) => if x = c then k + 1 else k) 0 t >= 3
    in allOf #"-" orelse allOf #"*" orelse allOf #"_" end

  fun atxHeading t =
    let
      val n = size t
      val h = runLength (t, 0, #"#")
    in
      if h >= 1 andalso h <= 6
         andalso (h = n orelse isBlank (String.sub (t, h)))
      then
        let
          val body = trim (String.extract (t, h, NONE))
          val m = size body
          fun trail i = if i > 0 andalso String.sub (body, i - 1) = #"#"
                        then trail (i - 1) else i
          val k = trail m
        in
          SOME (h, if k < m andalso (k = 0 orelse isBlank (String.sub (body, k - 1)))
                   then rtrim (String.substring (body, 0, k))
                   else body)
        end
      else NONE
    end

  (* An opening code fence: (character, length, info string). *)
  fun fenceOpen t =
    let
      fun try c =
        let
          val len = runLength (t, 0, c)
          val info = trim (String.extract (t, len, NONE))
        in
          if len >= 3 andalso not (c = #"`" andalso Char.contains info #"`")
          then SOME (c, len, info) else NONE
        end
    in case try #"`" of NONE => try #"~" | r => r end

  fun closesFence (c, len) t =
    let val run = runLength (t, 0, c)
    in run >= len andalso isBlankLine (String.extract (t, run, NONE)) end

  (* A list marker: its kind (the bullet, or the "." or ")" after a number),
     its width and its number. At most 9 digits, so the number fits an int. *)
  fun listMarker t =
    let
      val n = size t
      fun endsAt i = i = n orelse isBlank (String.sub (t, i))
      fun digits i = if i < n andalso Char.isDigit (String.sub (t, i))
                     then digits (i + 1) else i
      val d = digits 0
    in
      if n = 0 then NONE
      else if d = 0 then
        if Char.contains "-*+" (String.sub (t, 0)) andalso endsAt 1
        then SOME (String.sub (t, 0), 1, 1) else NONE
      else if d <= 9 andalso d < n andalso Char.contains ".)" (String.sub (t, d))
              andalso endsAt (d + 1)
      then SOME (String.sub (t, d), d + 1,
                 CharVector.foldl (fn (c, k) => k * 10 + Char.ord c - Char.ord #"0") 0
                   (String.substring (t, 0, d)))
      else NONE
    end

  datatype block =
      Para of string
    | Heading of int * string
    | Code of string * string                 (* info string, text *)
    | Rule
    | Quote of block list
    | List of { kind : char, start : int, loose : bool, items : block list list }

  (* The containers still open, innermost first, each with its finished
     children in reverse. An item's width is the indentation its lines need. *)
  datatype frame =
      Doc of block list
    | QuoteF of block list
    | ListF of { kind : char, start : int, loose : bool, items : block list list }
    | ItemF of int * block list

  (* The open block that takes lines, inside the innermost container; lines are
     in reverse. *)
  datatype leaf =
      NoLeaf
    | ParaL of string list
    | FenceL of { ch : char, len : int, indent : int, info : string, lines : string list }
    | IndentedL of string list

  fun addBlock (b, frame :: rest) =
        (case frame of
             Doc kids => Doc (b :: kids)
           | QuoteF kids => QuoteF (b :: kids)
           | ItemF (w, kids) => ItemF (w, b :: kids)
           | ListF _ => frame)                (* a list holds only items *)
        :: rest
    | addBlock (_, []) = []

  fun closeFrame (QuoteF kids :: rest) = addBlock (Quote (rev kids), rest)
    | closeFrame (ItemF (_, kids) :: ListF { kind, start, loose, items } :: rest) =
        ListF { kind = kind, start = start, loose = loose, items = rev kids :: items } :: rest
    | closeFrame (ListF { kind, start, loose, items } :: rest) =
        addBlock (List { kind = kind, start = start, loose = loose, items = rev items }, rest)
    | closeFrame frames = frames

  fun closeLeaf (leaf, frames) =
    let fun text lines = String.concat (List.map (fn l => l ^ "\n") (rev lines))
    in
      case leaf of
          NoLeaf => frames
        | ParaL lines =>
            addBlock (Para (rtrim (String.concatWith "\n" (rev lines))), frames)
        | FenceL { info, lines, ... } => addBlock (Code (info, text lines), frames)
        | IndentedL lines =>
            let
              fun dropBlank (l :: ls) = if isBlankLine l then dropBlank ls else l :: ls
                | dropBlank [] = []
            in addBlock (Code ("", text (dropBlank lines)), frames) end
    end

  fun closeAll (leaf, frames) =
    let
      fun go [Doc kids] = rev kids
        | go [] = []
        | go frames = go (closeFrame frames)
    in go (closeLeaf (leaf, frames)) end

  (* Make the innermost container ready for a new child that is not an item. A
     blank line between two children of an item makes the list loose. *)
  fun beforeChild (blankBefore, ListF l :: rest) =
        beforeChild (blankBefore, closeFrame (ListF l :: rest))
    | beforeChild (true, (item as ItemF (_, _ :: _))
                         :: ListF { kind, start, items, ... } :: rest) =
        item :: ListF { kind = kind, start = start, loose = true, items = items } :: rest
    | beforeChild (_, frames) = frames

  (* Match a line against the open containers, outermost first. Returns the
     containers it continues (innermost first), the number it does not, and the
     rest of the line. *)
  fun matchFrames (leaf, frames, line : line) =
    let
      fun go ([], matched, line) = (matched, 0, line)
        | go (frame :: inner, matched, line) =
            let
              fun continue line' = go (inner, frame :: matched, line')
              fun stop () = (matched, 1 + length inner, line)
              val indent = indentOf line
            in
              case frame of
                  Doc _ => continue line
                | ListF _ => continue line
                | QuoteF _ =>
                    (case if indent <= 3 then quoteMark line else NONE of
                         SOME line' => continue line'
                       | NONE => stop ())
                | ItemF (width, kids) =>
                    if isBlankLine (#2 line)
                    then
                      (* An item that starts with a blank line may not have a
                         second one. *)
                      if null kids andalso null inner
                         andalso (case leaf of NoLeaf => true | _ => false)
                      then stop ()
                      else continue (dropCols (width, line))
                    else if indent >= width then continue (dropCols (width, line))
                    else stop ()
            end
    in go (rev frames, [], line) end

  (* The line after a ">" and one optional space. *)
  and quoteMark line =
    let val line' = dropCols (indentOf line, line)
    in if String.isPrefix ">" (#2 line')
       then SOME (dropCols (1, dropChars (1, line')))
       else NONE
    end

  fun parseBlocks lines =
    let
      (* blankBefore: the line before was blank and lies between two blocks. *)
      fun loop ([], leaf, frames, _) = closeAll (leaf, frames)
        | loop (s :: rest, leaf, frames, blankBefore) =
            let
              val (matched, unmatched, line) = matchFrames (leaf, frames, (0, s))
              val blank = isBlankLine (#2 line)
              val indent = indentOf line
              fun add lines = (rest, lines, frames, false)
              fun other () = starts (rest, leaf, frames, matched, unmatched, line, blankBefore)
            in
              if unmatched > 0 then loop (other ())
              else
                case leaf of
                    FenceL { ch, len, indent = fenceIndent, info, lines } =>
                      if indent <= 3 andalso closesFence (ch, len) (ltrim (#2 line))
                      then loop (rest, NoLeaf, closeLeaf (leaf, frames), false)
                      else loop (add (FenceL
                             { ch = ch, len = len, indent = fenceIndent, info = info
                             , lines = #2 (dropCols (fenceIndent, line)) :: lines }))
                  | IndentedL lines =>
                      if blank
                      then loop (rest, IndentedL (#2 (dropCols (4, line)) :: lines), frames, true)
                      else if indent >= 4
                      then loop (add (IndentedL (#2 (dropCols (4, line)) :: lines)))
                      else loop (other ())
                  | _ => loop (other ())
            end

      (* Look for blocks that start on this line, then place what is left of it.
         Returns the arguments of the next `loop`. *)
      and starts (rest, leaf, frames, matched, unmatched, line, blankBefore) =
            let
              (* Close what the line does not continue, and the open leaf. *)
              fun closed () =
                let
                  fun drop (0, fs) = fs
                    | drop (k, fs) = drop (k - 1, closeFrame fs)
                in drop (unmatched, closeLeaf (leaf, frames)) end
              fun ready () = beforeChild (blankBefore, closed ())
              fun done b = (rest, NoLeaf, addBlock (b, ready ()), false)
              (* Go on inside a container that was just opened. *)
              fun inside (frames', line') =
                starts (rest, NoLeaf, frames', frames', 0, line', false)

              val indent = indentOf line
              val t = ltrim (#2 line)
              val inPara = case leaf of ParaL _ => true | _ => false

              fun listItem (kind, width, number) =
                let
                  val after = dropChars (width, dropCols (indent, line))
                  val gap = indentOf after
                  (* Five or more columns: the item starts with indented code. *)
                  val pad = if gap >= 5 orelse isBlankLine (#2 after) then 1 else gap
                  val item = ItemF (indent + width + pad, [])
                  fun fresh fs =
                    item :: ListF { kind = kind, start = number, loose = false, items = [] }
                    :: beforeChild (blankBefore, fs)
                  val frames' =
                    case closed () of
                        fs as ListF l :: outer =>
                          if #kind l = kind
                          then item :: ListF { kind = kind, start = #start l
                                             , loose = #loose l orelse blankBefore
                                             , items = #items l } :: outer
                          else fresh fs
                      | fs => fresh fs
                in inside (frames', dropCols (pad, after)) end

              (* Only a non-empty item numbered 1 may interrupt a paragraph. *)
              fun mayStart (_, width, number) =
                not (inPara andalso unmatched = 0)
                orelse (number = 1
                        andalso not (isBlankLine (String.extract (t, width, NONE))))

              fun remaining () =
                if t = "" then
                  let
                    val between =
                      case matched of
                          QuoteF _ :: _ => false
                        | ItemF (_, []) :: _ =>
                            (* the rest of a line with only a marker *)
                            unmatched > 0 orelse inPara
                        | _ => true
                  in (rest, NoLeaf, closed (), between) end
                else
                  case leaf of
                      ParaL lines => (rest, ParaL (t :: lines), frames, false)
                    | _ => (rest, ParaL [t], ready (), false)
            in
              if indent >= 4 then
                if inPara orelse t = "" then remaining ()
                else (rest, IndentedL [#2 (dropCols (4, line))], ready (), false)
              else
                case quoteMark line of
                    SOME line' => inside (QuoteF [] :: ready (), line')
                  | NONE =>
                case atxHeading t of
                    SOME h => done (Heading h)
                  | NONE =>
                case fenceOpen t of
                    SOME (ch, len, info) =>
                      (rest, FenceL { ch = ch, len = len, indent = indent, info = info
                                    , lines = [] },
                       ready (), false)
                  | NONE =>
                if isThematicBreak t then done Rule
                else
                  case listMarker t of
                      SOME m => if mayStart m then listItem m else remaining ()
                    | NONE => remaining ()
            end
    in
      loop (lines, NoLeaf, [Doc []], false)
    end

  (* ---------- blocks to nodes ---------- *)

  fun firstWord s =
    Substring.string (Substring.takel (not o Char.isSpace) (Substring.full s))

  fun blockNode b =
    case b of
        Para s => H.el "p" [] (inline s)
      | Heading (lvl, s) => H.el ("h" ^ Int.toString lvl) [] (inline s)
      | Code (info, text) =>
          let val attrs = if info = "" then []
                          else [("class", "language-" ^ firstWord info)]
          in H.el "pre" [] [H.el "code" attrs [H.text text]] end
      | Rule => H.void "hr" []
      | Quote kids => H.el "blockquote" [] (List.map blockNode kids)
      | List { kind, start, loose, items } =>
          let
            val ordered = kind = #"." orelse kind = #")"
            (* The paragraphs of a tight list have no <p>. *)
            fun child (Para s) = if loose then [blockNode (Para s)] else inline s
              | child b = [blockNode b]
            fun item kids = H.el "li" [] (List.concat (List.map child kids))
          in
            H.el (if ordered then "ol" else "ul")
              (if ordered andalso start <> 1 then [("start", Int.toString start)] else [])
              (List.map item items)
          end

  fun parse src = List.map blockNode (parseBlocks (splitLines src))

  fun toHtml src = H.renderList (parse src)
end
