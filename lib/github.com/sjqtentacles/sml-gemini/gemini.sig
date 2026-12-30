(* gemini.sig

   The Gemini protocol and gemtext markup, as a PURE codec. There is no
   networking here: no sockets and no TLS. This structure only parses and
   formats the textual wire forms (request lines, response header lines) and
   the line-oriented `text/gemini` (gemtext) markup. The same inputs always
   produce the same outputs under MLton and Poly/ML.

   Two parts:

   * Protocol — a Gemini request is a single line `gemini://host/path<CR><LF>`
     whose URL is limited to 1024 bytes; a response header is `<STATUS><SP><META><CR><LF>`
     where STATUS is a two-digit code. `Status.category` classifies a status
     code by its leading digit (1 input, 2 success, 3 redirect, 4 temporary
     failure, 5 permanent failure, 6 client-certificate).

   * gemtext — `Text.parse` turns a document into a list of typed lines and
     `Text.render` turns them back. Line types: text, link (`=> URL [label]`),
     heading (`#`/`##`/`###`), list item (`* `), quote (`>`), and preformat
     blocks (delimited by ```` ``` ```` toggles, optional alt text on the
     opening fence). Inside a preformat block every line is literal text.
     Parsing then rendering then parsing again is stable (a fixed point). *)

signature GEMINI =
sig
  (* ---------------- protocol: requests ---------------- *)
  type request = { scheme : string   (* e.g. "gemini" *)
                 , host   : string
                 , port   : int       (* default 1965 when absent *)
                 , path   : string    (* includes leading "/", may be "" *)
                 , query  : string }   (* after "?", "" when absent *)

  (* NONE unless the line is one absolute URL of at most 1024 bytes (not
     counting the terminator: CRLF, a bare LF, or none) with a well-formed
     scheme, a host, and a port, if given, in 1..65535. Userinfo, a fragment,
     and any CR, LF or NUL inside the line are rejected. An IPv6 literal keeps
     its brackets in `host`. *)
  val parseRequest  : string -> request option

  (* The request line, CRLF included. `formatRequestOpt` is NONE unless the
     line is one `parseRequest` accepts, with the same scheme, host and port (so
     not for a line break in a field, a port out of range, a path without
     "/", ...). `formatRequest` does not check the record, but always gives
     exactly one line: CR, LF and NUL in a field are percent-encoded. *)
  val formatRequestOpt : request -> string option
  val formatRequest    : request -> string

  (* ---------------- protocol: response header ---------------- *)
  type header = { status : int, meta : string }

  (* NONE unless the status is 10..69 and the line has no CR, LF or NUL before
     its terminator. The space after the status may be missing only for 4x, 5x
     and 6x. `raw` is the header line alone, without the response body. *)
  val parseHeader  : string -> header option

  (* The header line, CRLF included. `formatHeaderOpt` is NONE for a status
     outside 10..69 or a meta containing CR, LF or NUL. `formatHeader` does not
     check the status, but always gives exactly one line: CR, LF and NUL in the
     meta become spaces. *)
  val formatHeaderOpt : header -> string option
  val formatHeader    : header -> string

  (* ---------------- status categories ---------------- *)
  structure Status :
  sig
    datatype category =
        Input        (* 1x *)
      | Success      (* 2x *)
      | Redirect     (* 3x *)
      | TempFail     (* 4x: temporary failure *)
      | PermFail     (* 5x: permanent failure *)
      | ClientCert   (* 6x: client certificate required *)
      | Unknown of int

    val category : int -> category
  end

  (* ---------------- gemtext ---------------- *)
  structure Text :
  sig
    datatype line =
        Text    of string
      | Link    of { url : string, label : string option }
      | Heading of int * string                  (* level 1..3 *)
      | Item    of string                        (* list item text *)
      | Quote   of string                        (* quote text *)
      | Pre     of { alt : string option, lines : string list }

    (* Lines end at LF or CRLF; a CR elsewhere is kept as an ordinary
       character. `=>` with no URL is a Text line. *)
    val parse  : string -> line list

    (* Whatever `parse` returned is written so that it parses back to the same
       lines. In nodes built by hand, content that would start a line of
       another kind is adjusted: a line break in a link, heading, item, quote
       or alt text becomes a space; a line break in Text or in a Pre line
       starts another such line; whitespace in a URL is percent-encoded; Text
       that looks like another line type, and a Pre line that looks like a
       fence, get a leading space; heading levels are clamped to 1..3. A link
       with an empty url has no gemtext form: it reads back as Text or, if it
       has a label, with the label's first word as its url. *)
    val render : line list -> string
  end

  (* convenience aliases mirroring the spec's names *)
  val parseGemtext  : string -> Text.line list
  val renderGemtext : Text.line list -> string
end
