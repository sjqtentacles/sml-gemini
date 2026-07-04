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

  (* split into lines on LF / CR / CRLF; no trailing empty line for a final
     terminator. *)
  fun splitLines s =
    let
      val n = String.size s
      fun emit (start, i, acc) = String.substring (s, start, i - start) :: acc
      fun loop (i, start, acc) =
        if i >= n then
          (if i > start then List.rev (emit (start, i, acc)) else List.rev acc)
        else
          (case String.sub (s, i) of
             #"\n" => loop (i + 1, i + 1, emit (start, i, acc))
           | #"\r" =>
               let val j = if i + 1 < n andalso String.sub (s, i + 1) = #"\n"
                           then i + 2 else i + 1
               in loop (j, j, emit (start, i, acc)) end
           | _ => loop (i + 1, start, acc))
    in loop (0, 0, []) end

  (* ---- requests ---- *)

  fun parseRequest raw =
    if String.size raw > 1024 then NONE
    else
      let val url = stripEol raw in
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
              val (host, portOpt) =
                case indexWhere (authority, fn c => c = #":") of
                  NONE => (authority, NONE)
                | SOME k => (String.substring (authority, 0, k),
                             SOME (String.extract (authority, k + 1, NONE)))
              val (path, query) =
                case indexWhere (after, fn c => c = #"?") of
                  NONE => (after, "")
                | SOME k => (String.substring (after, 0, k), String.extract (after, k + 1, NONE))
              (* Parse the port via IntInf and bound it to the fixed 32-bit
                 range so the result is identical on MLton (default 32-bit int)
                 and Poly/ML (63-bit int): the all-digit check passes for a huge
                 port, but an unbounded `Int.fromString` raises Overflow past
                 2^31 on MLton while Poly/ML silently accepts a nonsensical
                 value. Out-of-range yields NONE (the request fails to parse).
                 A real port is 0..65535, well within 32-bit. *)
              val portResult =
                case portOpt of
                  NONE => SOME defaultPort
                | SOME p =>
                    if p <> "" andalso CharVector.all Char.isDigit p
                    then (case IntInf.fromString p of
                            SOME n =>
                              if n >= ~2147483648 andalso n <= 2147483647
                              then SOME (IntInf.toInt n) else NONE
                          | NONE => NONE)
                    else NONE
            in
              if scheme = "" orelse host = "" then NONE
              else case portResult of
                     NONE => NONE
                   | SOME port =>
                       SOME { scheme = scheme, host = host, port = port
                            , path = path, query = query }
            end
      end

  fun formatRequest ({scheme, host, port, path, query} : request) =
    scheme ^ "://" ^ host
    ^ (if port = defaultPort then "" else ":" ^ Int.toString port)
    ^ path
    ^ (if query = "" then "" else "?" ^ query)
    ^ "\r\n"

  (* ---- response header ---- *)

  fun parseHeader raw =
    let val s = stripEol raw in
      if String.size s < 2 then NONE
      else
        let val c0 = String.sub (s, 0) and c1 = String.sub (s, 1) in
          if not (Char.isDigit c0 andalso Char.isDigit c1) then NONE
          else
            let val status = (Char.ord c0 - Char.ord #"0") * 10
                           + (Char.ord c1 - Char.ord #"0")
            in
              if String.size s = 2 then SOME {status = status, meta = ""}
              else if String.sub (s, 2) = #" "
              then SOME {status = status, meta = String.extract (s, 3, NONE)}
              else NONE
            end
        end
    end

  fun pad2 n = if n >= 0 andalso n < 10 then "0" ^ Int.toString n else Int.toString n

  fun formatHeader ({status, meta} : header) = pad2 status ^ " " ^ meta ^ "\r\n"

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

    fun parseLink line =
      let
        val t = ltrim (String.extract (line, 2, NONE))
      in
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
          val rest = String.extract (line, level, NONE)
          val text = if String.size rest > 0 andalso String.sub (rest, 0) = #" "
                     then String.extract (rest, 1, NONE) else rest
        in Heading (level, text) end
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

    fun renderLine ln =
      case ln of
        Text t => [t]
      | Link {url, label} =>
          ["=> " ^ url ^ (case label of SOME l => " " ^ l | NONE => "")]
      | Heading (level, t) =>
          [String.implode (List.tabulate (level, fn _ => #"#")) ^ " " ^ t]
      | Item t => ["* " ^ t]
      | Quote t => [">" ^ t]
      | Pre {alt, lines} =>
          ("```" ^ (case alt of SOME a => a | NONE => "")) :: (lines @ ["```"])

    fun render nodes =
      String.concat
        (List.map (fn l => l ^ "\n") (List.concat (List.map renderLine nodes)))
  end

  val parseGemtext = Text.parse
  val renderGemtext = Text.render
end
