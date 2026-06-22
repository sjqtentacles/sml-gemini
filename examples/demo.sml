(* demo.sml - parse a Gemini request line and response header, classify a
   status code, then parse and re-render a small gemtext document.
   Deterministic: identical output on every run and on both compilers. *)

structure G = Gemini
structure T = Gemini.Text
structure St = Gemini.Status

(* --- request --- *)
val () = print "Request:\n"
val req = valOf (G.parseRequest "gemini://geminiprotocol.net/docs/?q=tls\r\n")
val () = print ("  host=" ^ #host req ^ " port=" ^ Int.toString (#port req)
                ^ " path=" ^ #path req ^ " query=" ^ #query req ^ "\n")
val () = print ("  formatted: " ^ String.toString (G.formatRequest req) ^ "\n")

(* --- response header + status category --- *)
val () = print "\nResponse headers:\n"
fun catName c =
  case c of
    St.Input => "Input" | St.Success => "Success" | St.Redirect => "Redirect"
  | St.TempFail => "TempFail" | St.PermFail => "PermFail"
  | St.ClientCert => "ClientCert" | St.Unknown n => "Unknown(" ^ Int.toString n ^ ")"
val () =
  List.app
    (fn raw =>
       case G.parseHeader raw of
         SOME {status, meta} =>
           print ("  " ^ Int.toString status ^ " [" ^ catName (St.category status)
                  ^ "] meta=" ^ meta ^ "\n")
       | NONE => print ("  <malformed>\n"))
    ["20 text/gemini\r\n", "30 gemini://example.org/new\r\n", "51 Not found\r\n"]

(* --- gemtext --- *)
val () = print "\nGemtext document parsed into lines:\n"
val doc =
  String.concat
    [ "# Project Gemini\n"
    , "=> gemini://geminiprotocol.net/ Home\n"
    , "* lightweight\n"
    , "> heavier than gopher, lighter than the web\n"
    , "```sh\n"
    , "echo hi\n"
    , "```\n" ]
fun describe ln =
  case ln of
    T.Text t => "text: " ^ t
  | T.Link {url, label} =>
      "link: " ^ url ^ (case label of SOME l => " (" ^ l ^ ")" | NONE => "")
  | T.Heading (n, t) => "h" ^ Int.toString n ^ ": " ^ t
  | T.Item t => "item: " ^ t
  | T.Quote t => "quote:" ^ t
  | T.Pre {alt, lines} =>
      "pre[" ^ (case alt of SOME a => a | NONE => "") ^ "]: "
      ^ Int.toString (List.length lines) ^ " line(s)"
val nodes = T.parse doc
val () = List.app (fn ln => print ("  " ^ describe ln ^ "\n")) nodes
val () = print ("\nRound-trips: "
                ^ Bool.toString (T.parse (T.render nodes) = nodes) ^ "\n")
