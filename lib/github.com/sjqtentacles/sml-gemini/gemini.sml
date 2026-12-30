(* gemini.sml - pure Gemini protocol + gemtext codec. No sockets, no TLS, no
   IO: only parsing and formatting of the textual wire forms. See gemini.sig. *)

structure Gemini :> GEMINI =
struct

  type request = { scheme : string, host : string, port : int
                 , path : string, query : string }
  type header  = { status : int, meta : string }

  val defaultPort = 1965

  (* ---- small string helpers ---- *)

  (* first index of substring `needle` in `s`, if any. *)
  fun findSub (s, needle) =
    let
      val n = String.size s and m = String.size needle
      fun matchAt i =
        let fun go j = j >= m orelse
                       (String.sub (s, i + j) = String.sub (needle, j) andalso go (j + 1))
        in go 0 end
      fun loop i = if i + m > n then NONE else if matchAt i then SOME i else loop (i + 1)
    in if m = 0 then SOME 0 else loop 0 end

  (* first index where predicate holds, if any. *)
  fun indexWhere (s, p) =
    let
      val n = String.size s
      fun go i = if i >= n then NONE else if p (String.sub (s, i)) then SOME i else go (i + 1)
    in go 0 end

  fun stripEol s =
    if String.isSuffix "\r\n" s then String.substring (s, 0, String.size s - 2)
    else if String.isSuffix "\n" s then String.substring (s, 0, String.size s - 1)
    else s

  fun isWs c = c = #" " orelse c = #"\t"

  fun ltrim s =
    let
      val n = String.size s
      fun go i = if i < n andalso isWs (String.sub (s, i)) then go (i + 1) else i
    in String.extract (s, go 0, NONE) end

  (* The physical lines of `s`: split at each LF, dropping one CR directly before
     it. A CR anywhere else is an ordinary character. *)
  fun physLines s =
    let
      fun chop [] = []
        | chop [last] = [last]
        | chop (l :: ls) =
            (if String.isSuffix "\r" l then String.substring (l, 0, String.size l - 1)
             else l) :: chop ls
    in chop (String.fields (fn c => c = #"\n") s) end

  (* As `physLines`, with no trailing empty line for a final terminator. *)
  fun splitLines s =
    case List.rev (physLines s) of
      "" :: ls => List.rev ls
    | ls => List.rev ls

  (* CR, LF and NUL may not appear inside a request or header line: letting
     them through would allow a second line to be injected. *)
  fun hasBreak s =
    CharVector.exists (fn c => c = #"\r" orelse c = #"\n" orelse c = #"\000") s

  (* ---- requests ---- *)

  (* RFC 3986: ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) *)
  fun isScheme s =
    s <> "" andalso Char.isAlpha (String.sub (s, 0))
    andalso CharVector.all
              (fn c => Char.isAlphaNum c orelse c = #"+" orelse c = #"-" orelse c = #".") s

  (* Split an authority into its host and the text after the port colon. A host
     in brackets is an IP literal and keeps its brackets. *)
  fun splitAuthority a =
    if String.isPrefix "[" a then
      case indexWhere (a, fn c => c = #"]") of
        NONE => NONE
      | SOME k =>
          let
            val host = String.substring (a, 0, k + 1)
            val rest = String.extract (a, k + 1, NONE)
          in
            if k = 1 then NONE
            else if rest = "" then SOME (host, NONE)
            else if String.isPrefix ":" rest
            then SOME (host, SOME (String.extract (rest, 1, NONE)))
            else NONE
          end
    else
      case indexWhere (a, fn c => c = #":") of
        NONE => SOME (a, NONE)
      | SOME k => SOME (String.substring (a, 0, k), SOME (String.extract (a, k + 1, NONE)))

  (* Parse the port via IntInf: the all-digit check passes for a huge port, and
     `Int.fromString` would then raise Overflow on MLton (32-bit int) but not on
     Poly/ML (63-bit int). Anything outside 1..65535 is no TCP port: NONE. *)
  fun parsePort p =
    if p <> "" andalso CharVector.all Char.isDigit p
    then (case IntInf.fromString p of
            SOME n => if n >= 1 andalso n <= 65535 then SOME (IntInf.toInt n) else NONE
          | NONE => NONE)
    else NONE

  (* The 1024-byte limit is on the URL, without its terminator. *)
  fun parseRequest raw =
    let val url = stripEol raw in
      if String.size url > 1024 orelse hasBreak url
         orelse CharVector.exists (fn c => c = #"#") url   (* no fragments *)
      then NONE
      else
        case findSub (url, "://") of
          NONE => NONE
        | SOME i =>
            let
              val scheme = String.substring (url, 0, i)
              val rest = String.extract (url, i + 3, NONE)
              val (authority, after) =
                case indexWhere (rest, fn c => c = #"/" orelse c = #"?") of
                  NONE => (rest, "")
                | SOME k => (String.substring (rest, 0, k), String.extract (rest, k, NONE))
              val (path, query) =
                case indexWhere (after, fn c => c = #"?") of
                  NONE => (after, "")
                | SOME k => (String.substring (after, 0, k), String.extract (after, k + 1, NONE))
              val hasUserinfo = CharVector.exists (fn c => c = #"@") authority
            in
              if not (isScheme scheme) orelse hasUserinfo then NONE
              else
                case splitAuthority authority of
                  NONE => NONE
                | SOME ("", _) => NONE
                | SOME (host, portOpt) =>
                    (case (case portOpt of NONE => SOME defaultPort | SOME p => parsePort p) of
                       NONE => NONE
                     | SOME port =>
                         SOME { scheme = scheme, host = host, port = port
                              , path = path, query = query })
            end
    end

  (* Percent-encode the characters that could end the line early. *)
  val encodeBreaks =
    String.translate
      (fn #"\r" => "%0D" | #"\n" => "%0A" | #"\000" => "%00" | c => String.str c)

  fun requestUrl ({scheme, host, port, path, query} : request) =
    scheme ^ "://" ^ host
    ^ (if port = defaultPort then "" else ":" ^ Int.toString port)
    ^ path
    ^ (if query = "" then "" else "?" ^ query)

  fun formatRequest r = encodeBreaks (requestUrl r) ^ "\r\n"

  (* Path and query are not compared: a "?" already in `path` makes a legal line
     that merely parses with the query split off. *)
  fun formatRequestOpt (r : request) =
    let val line = requestUrl r ^ "\r\n"
    in
      case parseRequest line of
        NONE => NONE
      | SOME r' =>
          if #scheme r' = #scheme r andalso #host r' = #host r
             andalso #port r' = #port r
          then SOME line else NONE
    end

  (* ---- response header ---- *)

  fun parseHeader raw =
    let val s = stripEol raw in
      if String.size s < 2 orelse hasBreak s then NONE
      else
        let val c0 = String.sub (s, 0) and c1 = String.sub (s, 1) in
          (* status codes are 10..69 *)
          if not (c0 >= #"1" andalso c0 <= #"6" andalso Char.isDigit c1) then NONE
          else
            let val status = (Char.ord c0 - Char.ord #"0") * 10
                           + (Char.ord c1 - Char.ord #"0")
            in
              (* only the failure classes (4x, 5x, 6x) may leave out the meta *)
              if String.size s = 2
              then (if status >= 40 then SOME {status = status, meta = ""} else NONE)
              else if String.sub (s, 2) = #" "
              then SOME {status = status, meta = String.extract (s, 3, NONE)}
              else NONE
            end
        end
    end

  fun formatHeaderOpt (h as {status, meta} : header) =
    let val line = Int.toString status ^ " " ^ meta ^ "\r\n"
    in if parseHeader line = SOME h then SOME line else NONE end

  fun pad2 n = if n >= 0 andalso n < 10 then "0" ^ Int.toString n else Int.toString n

  fun formatHeader ({status, meta} : header) =
    pad2 status ^ " "
    ^ String.map (fn c => if c = #"\r" orelse c = #"\n" orelse c = #"\000"
                          then #" " else c) meta
    ^ "\r\n"

  (* ---- status categories ---- *)

  structure Status =
  struct
    datatype category =
        Input | Success | Redirect | TempFail | PermFail | ClientCert
      | Unknown of int

    fun category n =
      case n div 10 of
        1 => Input
      | 2 => Success
      | 3 => Redirect
      | 4 => TempFail
      | 5 => PermFail
      | 6 => ClientCert
      | _ => Unknown n
  end

  (* ---- gemtext ---- *)

  structure Text =
  struct
    datatype line =
        Text    of string
      | Link    of { url : string, label : string option }
      | Heading of int * string
      | Item    of string
      | Quote   of string
      | Pre     of { alt : string option, lines : string list }

    fun countHash s =
      let
        val n = String.size s
        fun go i = if i < n andalso String.sub (s, i) = #"#" then go (i + 1) else i
      in go 0 end

    (* `=>` with no URL after it is not a link line, so it is plain text. *)
    fun parseLink line =
      let
        val t = ltrim (String.extract (line, 2, NONE))
      in
        if t = "" then Text line
        else
        case indexWhere (t, isWs) of
          NONE => Link {url = t, label = NONE}
        | SOME k =>
            let
              val url = String.substring (t, 0, k)
              val lab = ltrim (String.extract (t, k, NONE))
            in Link {url = url, label = if lab = "" then NONE else SOME lab} end
      end

    (* classify a non-fence line. *)
    fun classify line =
      if String.isPrefix "=>" line then parseLink line
      else if String.isPrefix "* " line then Item (String.extract (line, 2, NONE))
      else if String.isPrefix ">" line then Quote (String.extract (line, 1, NONE))
      else if String.size line > 0 andalso String.sub (line, 0) = #"#" then
        let
          val r = countHash line
          val level = if r > 3 then 3 else r
        in Heading (level, ltrim (String.extract (line, level, NONE))) end
      else Text line

    datatype state = Normal | InPre of string option * string list

    fun parse s =
      let
        val lines = splitLines s
        fun step (line, (st, acc)) =
          case st of
            Normal =>
              if String.isPrefix "```" line then
                let
                  val alt = String.extract (line, 3, NONE)
                  val altOpt = if alt = "" then NONE else SOME alt
                in (InPre (altOpt, []), acc) end
              else (Normal, classify line :: acc)
          | InPre (alt, ls) =>
              if String.isPrefix "```" line then
                (Normal, Pre {alt = alt, lines = List.rev ls} :: acc)
              else (InPre (alt, line :: ls), acc)
        val (finalSt, acc) = List.foldl step (Normal, []) lines
        val acc = case finalSt of
                    InPre (alt, ls) => Pre {alt = alt, lines = List.rev ls} :: acc
                  | Normal => acc
      in List.rev acc end

    (* ---- rendering ----
       Nodes built in code may hold text that gemtext cannot carry as it is.
       Rendering adjusts it so that a node never turns into lines of another
       kind; anything `parse` returned is written out unchanged. *)

    fun oneLine s = String.concatWith " " (physLines s)

    (* A link's URL ends at the first whitespace, so percent-encode it. *)
    val encodeUrl =
      String.translate
        (fn #" " => "%20" | #"\t" => "%09" | #"\n" => "%0A"
          | c => String.str c)

    fun guardFence l = if String.isPrefix "```" l then " " ^ l else l

    fun guardText l =
      case classify l of
        Text _ => guardFence l
      | _ => " " ^ l

    fun renderLine ln =
      case ln of
        Text t => List.map guardText (physLines t)
      | Link {url, label} =>
          ["=> " ^ encodeUrl url ^ (case label of SOME l => " " ^ oneLine l | NONE => "")]
      | Heading (level, t) =>
          [String.substring ("###", 0, Int.max (1, Int.min (3, level))) ^ " " ^ oneLine t]
      | Item t => ["* " ^ oneLine t]
      | Quote t => [">" ^ oneLine t]
      | Pre {alt, lines} =>
          ("```" ^ (case alt of SOME a => oneLine a | NONE => ""))
          :: (List.concat (List.map (List.map guardFence o physLines) lines) @ ["```"])

    (* A line whose own last character is CR needs a CRLF terminator, or the
       parser would take that CR for part of the terminator. *)
    fun terminate l = if String.isSuffix "\r" l then l ^ "\r\n" else l ^ "\n"

    fun render nodes =
      String.concat (List.map terminate (List.concat (List.map renderLine nodes)))
  end

  val parseGemtext = Text.parse
  val renderGemtext = Text.render
end
