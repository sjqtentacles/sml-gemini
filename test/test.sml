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
         diverges across compilers. `parseRequest` must return NONE for
         anything outside 1..65535. *)
      fun reqErr url =
        (if Option.isSome (G.parseRequest url) then "some" else "none")
        handle Overflow => "overflow"
             | _        => "other"
      val () = checkString "port 99999999999 -> NONE, not Overflow"
                 ("none", reqErr "gemini://h:99999999999/\r\n")
      val () = checkString "port 2147483648 -> NONE, not Overflow"
                 ("none", reqErr "gemini://h:2147483648/\r\n")
      (* the in-range boundary and a normal port still parse *)
      val () = checkString "port 2147483647 (max 32-bit) -> NONE"
                 ("none", reqErr "gemini://h:2147483647/\r\n")
      val () = checkString "port 65536 -> NONE" ("none", reqErr "gemini://h:65536/\r\n")
      val () = checkString "port 65535 parses" ("some", reqErr "gemini://h:65535/\r\n")
      val () = checkString "port 1 parses" ("some", reqErr "gemini://h:1/\r\n")
      val () = checkString "port 0 -> NONE" ("none", reqErr "gemini://h:0/\r\n")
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

      (* =============== strictness =============== *)
      fun xs n = CharVector.tabulate (n, fn _ => #"x")
      fun req s =
        case G.parseRequest s of
          NONE => "NONE"
        | SOME {scheme, host, port, path, query} =>
            String.concatWith "|" [scheme, host, Int.toString port, path, query]
      fun hdr s =
        case G.parseHeader s of
          NONE => "NONE" | SOME {status, meta} => Int.toString status ^ "|" ^ meta

      val () = section "parseRequest: the 1024-byte limit is on the URL"
      fun urlOf n = "gemini://h/" ^ xs (n - 11)
      fun fits s = Option.isSome (G.parseRequest s)
      val () = checkBool "1023 bytes + CRLF" (true, fits (urlOf 1023 ^ "\r\n"))
      val () = checkBool "1024 bytes + CRLF" (true, fits (urlOf 1024 ^ "\r\n"))
      val () = checkBool "1024 bytes, no terminator" (true, fits (urlOf 1024))
      val () = checkBool "1025 bytes + CRLF" (false, fits (urlOf 1025 ^ "\r\n"))
      val () = checkBool "1025 bytes, no terminator" (false, fits (urlOf 1025))

      val () = section "parseRequest: IPv6 literals"
      val () = checkString "with port" ("gemini|[::1]|1966|/|", req "gemini://[::1]:1966/\r\n")
      val () = checkString "without port" ("gemini|[2001:db8::1]|1965|/a|q", req "gemini://[2001:db8::1]/a?q\r\n")
      val () = checkString "unclosed bracket" ("NONE", req "gemini://[::1/\r\n")
      val () = checkString "junk after bracket" ("NONE", req "gemini://[::1]x/\r\n")
      val () = checkString "empty brackets" ("NONE", req "gemini://[]/\r\n")
      val () = checkString "empty port" ("NONE", req "gemini://[::1]:/\r\n")
      val () = checkString "formats with its port" ("gemini://[::1]:1966/\r\n",
                 G.formatRequest {scheme="gemini", host="[::1]", port=1966, path="/", query=""})

      val () = section "parseRequest: not an absolute Gemini URL"
      val () = checkString "userinfo" ("NONE", req "gemini://user@example.org/\r\n")
      val () = checkString "@ in path is fine" ("gemini|h|1965|/@a|b@c", req "gemini://h/@a?b@c\r\n")
      val () = checkString "fragment after path" ("NONE", req "gemini://h/p#frag\r\n")
      val () = checkString "fragment after host" ("NONE", req "gemini://h#frag\r\n")
      val () = checkString "scheme with a slash" ("NONE", req "/x?u=gemini://h/\r\n")
      val () = checkString "scheme starting with a digit" ("NONE", req "1a://h/\r\n")
      val () = checkString "other schemes parse" ("a+b-c.1|h|1965|/|", req "a+b-c.1://h/\r\n")

      val () = section "line breaks inside a line"
      val () = checkString "request, CRLF" ("NONE", req "gemini://h/a\r\nextra")
      val () = checkString "request, LF then CRLF" ("NONE", req "gemini://h/a\n\r\n")
      val () = checkString "request, lone CR" ("NONE", req "gemini://h/a\rb\r\n")
      val () = checkString "request, NUL" ("NONE", req "gemini://h/a\000\r\n")
      val () = checkString "header, second line" ("NONE", hdr "20 text/gemini\r\n# Hi\n")
      val () = checkString "header, lone CR" ("NONE", hdr "20 a\rb\r\n")
      val inject = {scheme="gemini", host="h", port=1965, path="/a\r\nb", query="c\000\nd"}
      val () = checkString "formatHeader keeps to one line"
                 ("20 a  31 gemini://evil/ \r\n",
                  G.formatHeader {status=20, meta="a\r\n31 gemini://evil/\000"})
      val () = checkString "formatRequest keeps to one line"
                 ("gemini://h/a%0D%0Ab?c%00%0Ad\r\n", G.formatRequest inject)
      val () = checkBool "formatHeaderOpt rejects them"
                 (false, Option.isSome (G.formatHeaderOpt {status=20, meta="a\r\nb"}))
      val () = checkBool "formatRequestOpt rejects them"
                 (false, Option.isSome (G.formatRequestOpt inject))

      val () = section "parseHeader: status range and missing meta"
      val () = checkString "05" ("NONE", hdr "05 x\r\n")
      val () = checkString "70" ("NONE", hdr "70 x\r\n")
      val () = checkString "99" ("NONE", hdr "99 x\r\n")
      val () = checkString "10" ("10|x", hdr "10 x\r\n")
      val () = checkString "69" ("69|x", hdr "69 x\r\n")
      val () = checkString "20 alone" ("NONE", hdr "20\r\n")
      val () = checkString "30 alone" ("NONE", hdr "30\r\n")
      val () = checkString "40 alone" ("40|", hdr "40\r\n")

      val () = section "the Opt formatters only emit legal lines"
      fun fh (st, m) = Option.isSome (G.formatHeaderOpt {status=st, meta=m})
      fun fr (sch, h, p, pa, q) =
        Option.isSome (G.formatRequestOpt {scheme=sch, host=h, port=p, path=pa, query=q})
      val () = checkBool "status 10" (true, fh (10, "x"))
      val () = checkBool "status 69, empty meta" (true, fh (69, ""))
      val () = checkBool "status 9" (false, fh (9, ""))
      val () = checkBool "status 70" (false, fh (70, "x"))
      val () = checkBool "status 200" (false, fh (200, "x"))
      val () = checkBool "status ~5" (false, fh (~5, ""))
      val () = checkBool "legal request" (true, fr ("gemini", "h", 65535, "/a", "q"))
      val () = checkBool "query already in path" (true, fr ("gemini", "h", 1965, "/a?b", ""))
      val () = checkString "formatRequest, query already in path" ("gemini://h/a?b\r\n",
                 G.formatRequest {scheme="gemini", host="h", port=1965, path="/a?b", query=""})
      val () = checkBool "port ~1" (false, fr ("gemini", "h", ~1, "/", ""))
      val () = checkBool "port 65536" (false, fr ("gemini", "h", 65536, "/", ""))
      val () = checkBool "path without slash" (false, fr ("gemini", "h", 1965, "x", ""))
      val () = checkBool "slash in host" (false, fr ("gemini", "h/x", 1965, "/", ""))
      val () = checkBool "over-long URL" (false, fr ("gemini", "h", 1965, "/" ^ xs 1024, ""))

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

      val () = section "gemtext: line terminators and whitespace"
      val () = checkBool "lone CR is kept" (true, T.parse "a\rb\n" = [T.Text "a\rb"])
      val () = checkBool "only one CR belongs to CRLF"
                 (true, T.parse "a\r\r\nb" = [T.Text "a\r", T.Text "b"])
      val () = checkBool "CR in a preformatted block"
                 (true, T.parse "```\n10%\r20%\n```\n" = [T.Pre {alt=NONE, lines=["10%\r20%"]}])
      val () = checkBool "heading drops all leading whitespace"
                 (true, T.parse "#  A\n##\tB\n###C\n"
                        = [T.Heading (1, "A"), T.Heading (2, "B"), T.Heading (3, "C")])
      val () = checkBool "=> without a URL is text"
                 (true, T.parse "=>\n=> \t\n" = [T.Text "=>", T.Text "=> \t"])

      val () = section "gemtext: rendering nodes built in code"
      fun back nodes = T.parse (T.render nodes) handle _ => [T.Text "raised"]
      val () = checkBool "heading level clamped"
                 (true, back [T.Heading (~1, "x"), T.Heading (0, "y"), T.Heading (5, "z")]
                        = [T.Heading (1, "x"), T.Heading (1, "y"), T.Heading (3, "z")])
      val () = checkBool "line break in an item"
                 (true, back [T.Item "a\n=> /evil"] = [T.Item "a => /evil"])
      val () = checkBool "CRLF in heading, quote and alt"
                 (true, back [T.Heading (1, "a\r\nb"), T.Quote "a\r\nb", T.Pre {alt=SOME "a\r\nb", lines=[]}]
                        = [T.Heading (1, "a b"), T.Quote "a b", T.Pre {alt=SOME "a b", lines=[]}])
      val () = checkBool "line break and space in a link"
                 (true, back [T.Link {url="/a b\n", label=SOME "c\n# d"}]
                        = [T.Link {url="/a%20b%0A", label=SOME "c # d"}])
      val () = checkBool "fence inside a preformatted block"
                 (true, back [T.Pre {alt=NONE, lines=["```", "a\n```b"]}]
                        = [T.Pre {alt=NONE, lines=[" ```", "a", " ```b"]}])
      val () = checkBool "text that looks like another line type"
                 (true, back [T.Text "# a", T.Text "=> /b", T.Text "* c", T.Text ">d", T.Text "```e"]
                        = [T.Text " # a", T.Text " => /b", T.Text " * c", T.Text " >d", T.Text " ```e"])
      val () = checkString "multi-line text stays multi-line text"
                 ("a\n => /evil\n", T.render [T.Text "a\n=> /evil"])

      (* every string of up to five of these characters *)
      fun strings 0 = [""]
        | strings n =
            let val t = strings (n - 1)
            in "" :: List.concat (List.map (fn c => List.map (fn s => str c ^ s) t)
                                  (String.explode "#=>* `\r\na")) end
      val () = checkBool "parse o render o parse = parse, exhaustively"
                 (true, List.all (fn s => T.parse (T.render (T.parse s)) = T.parse s) (strings 5))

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
