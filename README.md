# sml-smtp

[![CI](https://github.com/sjqtentacles/sml-smtp/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-smtp/actions/workflows/ci.yml)

SMTP (RFC 5321) command/response codec, RFC 5322 message assembly, and a pure
sans-IO client state machine for Standard ML.

Part of the `sjqtentacles` monorepo of SML libraries. It builds on
[`sml-codec`](https://github.com/sjqtentacles/sml-codec) (Base64 for AUTH
payloads) and [`sml-mime`](https://github.com/sjqtentacles/sml-mime)
(multipart assembly), both vendored.

## Features

- `SmtpCmd` — encode/decode for `EHLO`, `AUTH` (and, encode only, the bare
  Base64 answers to its challenges), `MAIL FROM` and
  `RCPT TO` with their parameters (`SIZE=1000`), `DATA`, `QUIT`, `RSET`, `STARTTLS`, `NOOP`, `HELO`.
- `SmtpResp` — reply code + text parsing; multi-line reply splitting
  (RFC 5321 section 4.2.1 `-` vs space separators).
- `SmtpMsg` — RFC 5322 message assembly with conventional header ordering,
  optional MIME multipart body via `Multipart.build`, and RFC 5322 `Date:`
  formatting.
- `SmtpClient` — pure client FSM: `step : session -> state -> reply option ->
  state * cmd list`. States: `Greeting -> Ehlo -> Auth -> MailFrom -> RcptTo ->
  Data -> Body -> Quit`.
- AUTH PLAIN (RFC 4616) and AUTH LOGIN (challenge/response) helpers.

## Status

Working — codec round-trips, AUTH vectors, full session traces, and MIME
multipart serialization are covered by the test suite.

## Portability

Pure Standard ML using only the Basis library (plus the vendored `sml-codec`
and `sml-mime`) — no FFI, no threads, no sockets. Verified on **MLton** and
**Poly/ML**, with identical, deterministic output across both.

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # run the suite under Poly/ML
make all-tests   # run under both
make clean
```

## Usage

```sml
(* Build an RFC 5322 message. *)
val msg =
  { from = "alice@example.com",
    to = ["bob@example.com"],
    cc = [],
    subject = "Hello",
    date = Smtp.formatDate
      { wday = 1, day = 22, mon = 6, year = 2026,
        hour = 9, min = 38, sec = 0, offsetMin = ~420 },
    headers = [],
    body = "Hello, world!",
    parts = [] }
val wire = Smtp.toString msg

(* MAIL FROM and RCPT TO with ESMTP parameters; parseCmdParams reads them back. *)
val line = Smtp.encodeCmdParams
             (Smtp.MAILFROM "alice@example.com", [("SIZE", SOME "1000")])
(* "MAIL FROM:<alice@example.com> SIZE=1000" *)

(* AUTH PLAIN payload. *)
val token = Smtp.authPlain { user = "alice", pass = "secret" }

(* Drive the client FSM. *)
val session =
  { client = "mail.example.com",
    mech = SOME (Smtp.Plain { user = "alice", pass = "secret" }),
    from = "alice@example.com",
    rcpts = ["bob@example.com"],
    authOk = false }
val (state, cmds) = Smtp.step session Smtp.Greeting (SOME { code = 220, text = "ready" })
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
encodes/parses commands and replies, assembles an RFC 5322 message, formats a
date, builds an AUTH PLAIN payload, and drives the client FSM through a
Greeting -> Ehlo -> MailFrom transition (output is byte-identical under MLton
and Poly/ML):

```
encodeCmd:
  EHLO mail.example.com
  MAIL FROM:<alice@example.com>
  RCPT TO:<bob@example.com>

parseCmdParams round-trip:
  "MAIL FROM:<alice@example.com> SIZE=1000" -> MAIL FROM:<alice@example.com> SIZE=1000

parseReply:
  "250 OK" -> code=250 text="OK"

splitReplies on a multi-line block:
  250 "first line"
  250 "second line"
  250 "last line"

toString of a fixed message:
Date: Mon, 22 Jun 2026 09:38:00 -0700
From: alice@example.com
To: bob@example.com
Subject: Hello

Hi Bob,

See you soon.

formatDate:
  Mon, 22 Jun 2026 09:38:00 -0700

authPlain:
  AGFsaWNlAHMzY3IzdA==

FSM trace (Greeting -> Ehlo -> MailFrom):
  Greeting + 220 -> Ehlo sends [EHLO mail.example.com]
  Ehlo + 250 -> MailFrom sends [MAIL FROM:<alice@example.com>]
```

## Dependencies

- [`sml-codec`](https://github.com/sjqtentacles/sml-codec) — `Base64.encode` for
  AUTH payloads.
- [`sml-mime`](https://github.com/sjqtentacles/sml-mime) — `Multipart.build` for
  multipart message bodies (transitively vendors `sml-http` and `sml-uri`).

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-smtp
smlpkg sync
```

Then reference the library basis from your own `.mlb`:

```
lib/github.com/sjqtentacles/sml-smtp/sml-smtp.mlb
```

## License

MIT. See [LICENSE](LICENSE).
