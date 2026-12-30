# sml-gemini

[![CI](https://github.com/sjqtentacles/sml-gemini/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-gemini/actions/workflows/ci.yml)

A pure Standard ML codec for the **Gemini protocol** and **gemtext** markup.

This library is a **pure codec only**: there are no sockets and no TLS. It
parses and formats the textual wire forms — request lines, response header
lines — and the line-oriented `text/gemini` markup. The same inputs always
produce the same outputs under **MLton** and **Poly/ML**.

- **Protocol** — a request is a single line `gemini://host/path<CR><LF>` (URL max
  1024 bytes); a response header is `<STATUS><SP><META><CR><LF>` with a
  two-digit status. `Gemini.Status.category` classifies a status by its
  leading digit. `parseRequest` returns `NONE` for a port outside 1..65535,
  userinfo, a fragment, or a malformed scheme, and both parsers do for a line
  break inside the line. `formatRequest` and `formatHeader` always give exactly
  one line, so an untrusted field cannot inject another (a line break is
  percent-encoded in a request and becomes a space in a header); the `...Opt`
  variants return `NONE` for a value that is not a legal line.
- **gemtext** — `Gemini.Text.parse` turns a document into typed lines, and
  `Gemini.Text.render` turns them back; `parse ∘ render ∘ parse` is a fixed
  point. Line types: text, link, heading, list item, quote, and preformat
  blocks (inside which every line is literal). `render` keeps nodes built in
  code from turning into lines of another kind (see `gemini.sig`).

## API

```sml
structure Gemini : sig
  type request = { scheme : string, host : string, port : int
                 , path : string, query : string }
  val parseRequest  : string -> request option   (* default port 1965 *)
  val formatRequestOpt : request -> string option
  val formatRequest : request -> string

  type header = { status : int, meta : string }
  val parseHeader  : string -> header option
  val formatHeaderOpt : header -> string option
  val formatHeader : header -> string

  structure Status : sig
    datatype category =
        Input | Success | Redirect | TempFail | PermFail | ClientCert
      | Unknown of int
    val category : int -> category
  end

  structure Text : sig
    datatype line =
        Text    of string
      | Link    of { url : string, label : string option }
      | Heading of int * string
      | Item    of string
      | Quote   of string
      | Pre     of { alt : string option, lines : string list }
    val parse  : string -> line list
    val render : line list -> string
  end

  val parseGemtext  : string -> Text.line list
  val renderGemtext : Text.line list -> string
end
```

## Example

```sml
val SOME r = Gemini.parseRequest "gemini://geminiprotocol.net/docs/?q=tls\r\n"
(* r = {scheme="gemini", host="geminiprotocol.net", port=1965,
        path="/docs/", query="q=tls"} *)

val SOME {status=20, meta} = Gemini.parseHeader "20 text/gemini\r\n"
val Gemini.Status.Success = Gemini.Status.category 20

val nodes = Gemini.Text.parse "# Title\n=> /x A link\n* item\n"
(* [Heading (1, "Title"), Link {url="/x", label=SOME "A link"}, Item "item"] *)
val true = (Gemini.Text.parse (Gemini.Text.render nodes) = nodes)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Request:
  host=geminiprotocol.net port=1965 path=/docs/ query=q=tls
  formatted: gemini://geminiprotocol.net/docs/?q=tls\r\n

Response headers:
  20 [Success] meta=text/gemini
  30 [Redirect] meta=gemini://example.org/new
  51 [PermFail] meta=Not found

Gemtext document parsed into lines:
  h1: Project Gemini
  link: gemini://geminiprotocol.net/ (Home)
  item: lightweight
  quote: heavier than gopher, lighter than the web
  pre[sh]: 1 line(s)

Round-trips: true
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-gemini
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-gemini/gemini.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-gemini/
  gemini.sig    GEMINI signature
  gemini.sml    protocol + gemtext codec
  sources.mlb / gemini.mlb
examples/
  demo.sml      request/header/gemtext walkthrough
test/
  harness.sml   shared assertion harness
  test.sml      Gemini wire-form + gemtext vectors (123 checks)
  entry.sml / main.sml
tools/polybuild Poly/ML build wrapper
```

## Tests

123 deterministic checks against real Gemini wire forms and gemtext: request
parsing (default/explicit port, query, host-only, malformed, the 1024-byte
limit, oversized ports rejected identically on both compilers),
`formatRequest` round-trips; response header parse/format with
two-digit padding, empty meta and rejected statuses; status `category` across all six classes
plus `Unknown`; every gemtext line type, preformat blocks (with/without alt,
literal contents, unterminated-at-EOF), CRLF handling, and `parse`/`render`
fixed-point round-trips. Run `make all-tests` to verify byte-identical output
under both compilers.

## License

MIT. See [LICENSE](LICENSE).
