(* Tests for sml-gemini: Gemini protocol (request line + response header) and
   gemtext markup. Reference vectors are real Gemini wire forms and gemtext
   documents from the Gemini protocol specification. *)

structure Tests =
struct
  open Harness
  structure G = Gemini
  structure T = Gemini.Text
  structure St = Gemini.Status

  (* render a request option for failure messages *)
  fun reqEq (a : G.request, b : G.request) = a = b

  fun runAll () =
    let
      (* =============== requests =============== *)
      val () = section "parseRequest"
      val r0 = G.parseRequest "gemini://geminiprotocol.net/\r\n"
      val () = checkBool "canonical request parses" (true, Option.isSome r0)
      val () = checkString "scheme"    ("gemini", #scheme (valOf r0))
      val () = checkString "host"      ("geminiprotocol.net", #host (valOf r0))
      val () = checkInt    "default port 1965" (1965, #port (valOf r0))
      val () = checkString "path"      ("/", #path (valOf r0))
      val () = checkString "query"     ("", #query (valOf r0))

      val r1 = valOf (G.parseRequest "gemini://example.org:1966/a/b?q=1\r\n")
      val () = checkInt    "explicit port" (1966, #port r1)
      val () = checkString "nested path"   ("/a/b", #path r1)
      val () = checkString "query string"  ("q=1", #query r1)

      val r2 = valOf (G.parseRequest "gemini://example.org\r\n")
      val () = checkString "host only -> empty path" ("", #path r2)

      val () = checkBool "no scheme separator -> NONE"
                 (true, not (Option.isSome (G.parseRequest "geminiprotocol.net/\r\n")))
      val () = checkBool "empty host -> NONE"
                 (true, not (Option.isSome (G.parseRequest "gemini:///path\r\n")))
      val () = checkBool "over 1024 bytes -> NONE"
                 (true, not (Option.isSome
                   (G.parseRequest ("gemini://h/" ^ String.implode (List.tabulate (1100, fn _ => #"x")) ^ "\r\n"))))
      val () = checkBool "accepts a bare LF terminator"
                 (true, Option.isSome (G.parseRequest "gemini://h/p\n"))

      val () = section "parseRequest: oversized port (cross-compiler bounded parse)"
      (* An all-digit port past the fixed 32-bit range must yield NONE (the
         documented failure), never a raw `Overflow`. The digit check passes,
         but MLton's default `int` is 32-bit and `Int.fromString` raises
         `Overflow` past 2^31, while Poly/ML's 63-bit `int` silently accepts a
         nonsensical port -- so an unbounded parse both crashes MLton and
         diverges across compilers. `parseRequest` must return NONE out of
         range. A real port is 0..65535, so bounding to 32-bit loses nothing. *)
      fun reqErr url =
        (if Option.isSome (G.parseRequest url) then "some" else "none")
        handle Overflow => "overflow"
             | _        => "other"
      val () = checkString "port 99999999999 -> NONE, not Overflow"
                 ("none", reqErr "gemini://h:99999999999/\r\n")
      val () = checkString "port 2147483648 -> NONE, not Overflow"
                 ("none", reqErr "gemini://h:2147483648/\r\n")
      (* the in-range boundary and a normal port still parse *)
      val () = checkString "port 2147483647 (max 32-bit) still parses"
                 ("some", reqErr "gemini://h:2147483647/\r\n")
      val rPort = valOf (G.parseRequest "gemini://h:8080/\r\n")
      val () = checkInt "normal port 8080 still parses" (8080, #port rPort)

      val () = section "formatRequest"
      val () = checkString "canonical round form"
                 ("gemini://geminiprotocol.net/\r\n",
                  G.formatRequest {scheme="gemini", host="geminiprotocol.net",
                                   port=1965, path="/", query=""})
      val () = checkString "non-default port emitted"
                 ("gemini://example.org:1966/a/b?q=1\r\n",
                  G.formatRequest {scheme="gemini", host="example.org",
                                   port=1966, path="/a/b", query="q=1"})
      val () = checkBool "request round-trips parse.format.parse"
                 (true, reqEq (r1, valOf (G.parseRequest (G.formatRequest r1))))

      (* =============== response header =============== *)
      val () = section "parseHeader / formatHeader"
      val h0 = valOf (G.parseHeader "20 text/gemini\r\n")
      val () = checkInt    "status 20" (20, #status h0)
      val () = checkString "meta text/gemini" ("text/gemini", #meta h0)
      val h1 = valOf (G.parseHeader "30 gemini://example.org/new\r\n")
      val () = checkInt    "redirect status 30" (30, #status h1)
      val () = checkString "redirect meta" ("gemini://example.org/new", #meta h1)
      val h2 = valOf (G.parseHeader "51\r\n")
      val () = checkInt    "status with empty meta" (51, #status h2)
      val () = checkString "empty meta" ("", #meta h2)
      val () = checkBool "non-digit status -> NONE"
                 (true, not (Option.isSome (G.parseHeader "x0 oops\r\n")))
      val () = checkString "format header"
                 ("20 text/gemini\r\n", G.formatHeader {status=20, meta="text/gemini"})
      val () = checkString "format pads single digit"
                 ("09 \r\n", G.formatHeader {status=9, meta=""})
      val () = checkBool "header round-trips"
                 (true, h1 = valOf (G.parseHeader (G.formatHeader h1)))

      (* =============== status categories =============== *)
      val () = section "Status.category"
      val () = checkBool "10 -> Input"      (true, St.category 10 = St.Input)
      val () = checkBool "20 -> Success"    (true, St.category 20 = St.Success)
      val () = checkBool "31 -> Redirect"   (true, St.category 31 = St.Redirect)
      val () = checkBool "44 -> TempFail"   (true, St.category 44 = St.TempFail)
      val () = checkBool "51 -> PermFail"   (true, St.category 51 = St.PermFail)
      val () = checkBool "60 -> ClientCert" (true, St.category 60 = St.ClientCert)
      val () = checkBool "99 -> Unknown"    (true, St.category 99 = St.Unknown 99)

      (* =============== gemtext =============== *)
      val () = section "gemtext: individual line types"
      val () = checkBool "plain text"
                 (true, T.parse "hello world\n" = [T.Text "hello world"])
      val () = checkBool "heading levels"
                 (true, T.parse "# H1\n## H2\n### H3\n"
                        = [T.Heading (1, "H1"), T.Heading (2, "H2"), T.Heading (3, "H3")])
      val () = checkBool "link with label"
                 (true, T.parse "=> gemini://example.org/ Example capsule\n"
                        = [T.Link {url="gemini://example.org/", label=SOME "Example capsule"}])
      val () = checkBool "link without label"
                 (true, T.parse "=> /relative\n"
                        = [T.Link {url="/relative", label=NONE}])
      val () = checkBool "list item"
                 (true, T.parse "* first\n* second\n"
                        = [T.Item "first", T.Item "second"])
      val () = checkBool "quote"
                 (true, T.parse "> be excellent\n"
                        = [T.Quote " be excellent"])
      val () = checkBool "asterisk without space is text"
                 (true, T.parse "*not a list\n" = [T.Text "*not a list"])
      val () = checkBool "blank line is empty text"
                 (true, T.parse "a\n\nb\n" = [T.Text "a", T.Text "", T.Text "b"])

      val () = section "gemtext: preformat blocks"
      val pre = T.parse "```python\nprint(1)\n=> not a link in here\n```\n"
      val () = checkBool "preformat captures literal lines"
                 (true, pre = [T.Pre {alt=SOME "python",
                                      lines=["print(1)", "=> not a link in here"]}])
      val () = checkBool "preformat without alt"
                 (true, T.parse "```\nliteral\n```\n"
                        = [T.Pre {alt=NONE, lines=["literal"]}])
      val () = checkBool "unterminated preformat closes at EOF"
                 (true, T.parse "```\nx\ny\n"
                        = [T.Pre {alt=NONE, lines=["x", "y"]}])

      val () = section "gemtext: full document round-trip"
      val doc =
        String.concat
          [ "# Welcome\n"
          , "\n"
          , "A line of text.\n"
          , "=> gemini://geminiprotocol.net/ Project Gemini\n"
          , "=> /local Local link\n"
          , "## Lists\n"
          , "* one\n"
          , "* two\n"
          , "> a quotation\n"
          , "```sh\n"
          , "echo hi\n"
          , "```\n"
          , "the end\n" ]
      val nodes = T.parse doc
      val () = checkInt "document line count" (11, List.length nodes)
      val () = checkBool "render then parse is a fixed point"
                 (true, T.parse (T.render nodes) = nodes)
      val () = checkBool "CRLF document parses same as LF"
                 (true, T.parse "# H\r\n=> /x Y\r\n" = T.parse "# H\n=> /x Y\n")
      val () = checkBool "parseGemtext alias matches Text.parse"
                 (true, G.parseGemtext doc = nodes)
      val () = checkString "renderGemtext alias matches Text.render"
                 (T.render nodes, G.renderGemtext nodes)
      val () = checkBool "double round-trip stable"
                 (true, T.parse (T.render (T.parse (T.render nodes))) = nodes)
    in
      Harness.run ()
    end

  val run = runAll
end
