(* smtp.sig

   SMTP (RFC 5321) command/response codec plus RFC 5322 message assembly, as a
   pure sans-IO client state machine.

   The codec layer is total and side-effect free: `SmtpCmd.encode` turns a
   structured command into its on-wire line (without the trailing CRLF, which
   the caller appends), `SmtpCmd.parse` parses a single command line back, and
   `SmtpResp.parse` reads a single reply line (code + text). `SmtpResp.split`
   breaks a multi-line server reply (RFC 5321 section 4.2.1: a "reply-list"
   whose lines share a code and use a `-` separator on all but the last line,
   which uses a space) into its constituent replies.

   `SmtpMsg` builds an RFC 5322 message. Headers are emitted in the
   conventional order (Date, From, To, Cc, Subject, Message-Id, MIME-Version
   when there are parts, Content-Type) followed by any caller-supplied extra
   headers; a blank line separates the header block from the body. When
   `parts` is non-empty the message is serialized as `multipart/mixed` using
   the vendored sml-mime `Multipart.build`, and `body` is used as the preamble.

   `SmtpClient` is the client FSM. A `step` consumes the current state and the
   server's latest reply (or NONE for the initial greeting) and returns the
   next state together with the list of commands the caller should send. The
   caller is responsible for transport (opening the TCP connection, writing
   command lines with trailing CRLF, reading reply lines). The state machine
   is pure: the same `(state, reply)` always yields the same `(state', cmds)`.

   States
   ------
     Greeting  -> waiting for the server's 220 banner
     Ehlo      -> sent EHLO, awaiting 250 (multi-line) with the extension list
     Auth      -> mid-AUTH (PLAIN or LOGIN); sub-steps track the challenge
     MailFrom  -> sent MAIL FROM, awaiting 250
     RcptTo    -> sending RCPT TO (one per recipient), awaiting 250
     Data      -> sent DATA, awaiting 354 "start mail input"
     Body      -> writing message bytes, awaiting 250 "queued"
     Quit      -> sent QUIT, awaiting 221; the session is over after that

   All states transition on a reply. An unexpected 4xx/5xx at any step moves
   to `Failed` and sends QUIT (so the caller closes cleanly); a 2xx/3xx
   that matches the expected advancement moves forward. *)

signature SMTP =
sig
  (* Raised by `encodeCmd`, `splitReplies` and `toString` on input that has no
     valid wire form. *)
  exception Smtp of string

  (* ---- Commands (RFC 5321 section 4.1) ---- *)

  datatype smtpCmd =
      EHLO of string                          (* client hostname              *)
    | AUTH of string * string                 (* mechanism, initial response  *)
    | AUTHRESP of string                      (* answer to a 334 challenge    *)
    | MAILFROM of string                      (* reverse-path, "" if null     *)
    | RCPTTO of string                        (* forward-path                 *)
    | DATA
    | QUIT
    | RSET
    | STARTTLS
    | NOOP
    | HELO of string

  (* Encode a command to its wire form WITHOUT the trailing CRLF. The path
     of MAILFROM/RCPTTO is enclosed in `<>` unless it already is or is the
     null path `<>` (passed as such or as ""). AUTH's initial response is
     appended after a single space; an empty response means "no initial response" (AUTH LOGIN
     first step), in which case nothing follows the mechanism. AUTHRESP is the
     Base64 text alone, with no verb (RFC 4954 section 4). Raises Smtp on a
     CR, LF or NUL in any argument, on a path with white space or an inner `<`
     or `>` outside a quoted string, on an empty RCPTTO path, and on an
     empty EHLO/HELO domain. *)
  val encodeCmd : smtpCmd -> string

  (* Parse a single command line (case-insensitive verb, case-preserving
     argument). NONE on an unrecognized verb or a structurally malformed line,
     such as a MAIL FROM or RCPT TO without a colon and a path, with a malformed
     path or parameter, or RCPT TO:<>. The path of MAILFROM/RCPTTO is returned
     without its angle brackets; parameters after it are checked but not
     returned, see parseCmdParams. Do not pass it
     the client's answer to a 334 challenge: that has no verb, and Base64 text
     such as `QUIT` would read as a command. *)
  val parseCmd : string -> smtpCmd option

  (* An ESMTP parameter `KEYWORD` or `KEYWORD=value` of MAIL FROM or RCPT TO,
     such as ("SIZE", SOME "1000"). Keywords keep the case they were given in. *)
  type param = string * string option

  (* parseCmd together with the parameters, in order; [] for other commands. *)
  val parseCmdParams : string -> (smtpCmd * param list) option

  (* encodeCmd with parameters, each written after a space. Also raises Smtp on a
     malformed parameter, and on parameters for a command other than MAILFROM
     and RCPTTO. *)
  val encodeCmdParams : smtpCmd * param list -> string

  (* ---- Replies (RFC 5321 section 4.2) ---- *)

  type smtpReply = { code : int, text : string }

  (* Parse a single reply line "NNN text"; the text may be absent. NONE on a malformed line (non-numeric
     code, or code outside 000..999). *)
  val parseReply : string -> smtpReply option

  (* Split a complete server reply block (one or more lines, CRLF-separated or
     newline-separated) into its constituent reply lines per RFC 5321 4.2.1:
     lines sharing a code use `code-text` until the final `code text`. Raises
     Smtp if the block is empty, a line is malformed, or a `code-text` line is
     followed by a line with another code. *)
  val splitReplies : string -> smtpReply list

  (* ---- RFC 5322 message assembly ---- *)

  (* A MIME part for a multipart message. `headers` are raw header lines
     WITHOUT the trailing CRLF (e.g. "Content-Type: text/plain; charset=utf-8");
     `body` is the part content. *)
  type mimePart =
    { headers : string list, body : string }

  (* An RFC 5322 message. `headers` are extra headers appended after the
     conventional ones (caller-supplied); `date` is an RFC 5322 date string
     (e.g. "Mon, 22 Jun 2026 09:38:00 -0700"); `parts` is non-empty for a
     multipart message. *)
  type smtpMsg =
    { from    : string,
      to      : string list,
      cc      : string list,
      subject : string,
      date    : string,
      headers : (string * string) list,
      body    : string,
      parts   : mimePart list }

  (* Serialize a message to its wire form (header block, blank line, body).
     For a multipart message, emits a Content-Type: multipart/mixed header and
     uses the vendored Multipart.build to assemble the body; `body` becomes the
     preamble before the first boundary. The boundary is chosen so that it
     occurs in neither the preamble nor a part. Lines are CRLF-terminated. A
     header line over 998 characters is folded at white space. Raises Smtp on a
     malformed header name, on a CR, LF or NUL in a header value (a value
     already folded as CRLF plus white space is accepted), and on a header line
     that is too long and cannot be folded. *)
  val toString : smtpMsg -> string

  (* Format an RFC 5322 Date header value from broken-down components in UTC.
     `wday` is 0=Sun..6=Sat; `mon` is 1..12; the offset is signed minutes from
     UTC (e.g. -420 for PDT). Produces e.g.
       "Mon, 22 Jun 2026 09:38:00 -0700" *)
  val formatDate : { wday : int, day : int, mon : int, year : int,
                     hour : int, min : int, sec : int,
                     offsetMin : int } -> string

  (* ---- AUTH helpers (RFC 4616 / AUTH LOGIN) ---- *)

  (* AUTH PLAIN payload: `\0user\0pass` Base64-encoded. The three-field form
     (authzid \0 authcid \0 passwd); when authzid is empty it is omitted,
     matching the common two-field form. *)
  val authPlain : { user : string, pass : string } -> string

  (* AUTH PLAIN payload with an explicit authorization identity. *)
  val authPlainAs : { authzid : string, user : string, pass : string } -> string

  (* The sequence of (prompt, response) pairs for AUTH LOGIN, given user and
     password. The caller sends "AUTH LOGIN" (no initial response), then
     responds to the server's Base64 "Username:" prompt with Base64(user), and
     to the "Password:" prompt with Base64(pass). This returns the two
     Base64-encoded responses in order. *)
  val authLoginResponses : { user : string, pass : string } -> string * string

  (* ---- Client FSM ---- *)

  datatype smtpState =
      Greeting
    | Ehlo
    | Auth of authMech * authStep
    | MailFrom
    | RcptTo of string list   (* remaining recipients, first is next          *)
    | Data
    | Body
    | Quit
    | Failed of string         (* unrecoverable error; QUIT sent, as in Quit   *)

  and authMech =
      Plain of { user : string, pass : string }
    | Login  of { user : string, pass : string }

  and authStep =
      AuthInit                (* about to send AUTH, awaiting first challenge *)
    | AuthUser                (* sent AUTH LOGIN, awaiting Username challenge  *)
    | AuthPass                (* sent username, awaiting Password challenge    *)

  (* A session description: everything the FSM needs to drive one transaction. *)
  type session =
    { client   : string,            (* EHLO/HELO hostname                       *)
      mech     : authMech option,   (* NONE => skip AUTH                        *)
      from     : string,            (* reverse-path                             *)
      rcpts    : string list,       (* forward-paths                            *)
      authOk   : bool               (* set true once AUTH completes (internal)  *)
    }

  (* Advance the FSM by one step. `reply` is the server's latest reply (NONE
     while waiting for the banner in `Greeting`, which stays put). Returns the next state
     and the commands the caller should send (in order). On a fatal server
     error (4xx/5xx where a 2xx/3xx was expected) the state becomes `Failed`
     and the command list is `[QUIT]`. The reply to a QUIT gives `(Quit, [])`:
     no command is left to send. *)
  val step : session -> smtpState -> smtpReply option -> smtpState * smtpCmd list

  (* Human-readable state label (for tracing / debugging). *)
  val stateLabel : smtpState -> string
end
