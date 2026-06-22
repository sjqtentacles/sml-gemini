(* gemini.sig

   The Gemini protocol and gemtext markup, as a PURE codec. There is no
   networking here: no sockets and no TLS. This structure only parses and
   formats the textual wire forms (request lines, response header lines) and
   the line-oriented `text/gemini` (gemtext) markup. The same inputs always
   produce the same outputs under MLton and Poly/ML.

   Two parts:

   * Protocol — a Gemini request is a single line `gemini://host/path<CR><LF>`
     limited to 1024 bytes; a response header is `<STATUS><SP><META><CR><LF>`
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

  val parseRequest  : string -> request option
  val formatRequest : request -> string

  (* ---------------- protocol: response header ---------------- *)
  type header = { status : int, meta : string }

  val parseHeader  : string -> header option
  val formatHeader : header -> string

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

    val parse  : string -> line list
    val render : line list -> string
  end

  (* convenience aliases mirroring the spec's names *)
  val parseGemtext  : string -> Text.line list
  val renderGemtext : Text.line list -> string
end
