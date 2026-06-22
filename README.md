# sml-smtp

[![CI](https://github.com/sjqtentacles/sml-smtp/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-smtp/actions/workflows/ci.yml)

SMTP (RFC 5321) command/response codec, RFC 5322 message assembly, and a pure
sans-IO client state machine for Standard ML.

Part of the `sjqtentacles` monorepo of SML libraries. It builds on
[`sml-codec`](https://github.com/sjqtentacles/sml-codec) (Base64 for AUTH
payloads) and [`sml-mime`](https://github.com/sjqtentacles/sml-mime)
(multipart assembly), both vendored.

## Features

- `SmtpCmd` — encode/decode for `EHLO`, `AUTH`, `MAIL FROM`, `RCPT TO`, `DATA`,
  `QUIT`, `RSET`, `STARTTLS`, `NOOP`, `HELO`.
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
