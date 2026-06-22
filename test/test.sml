(* Tests for sml-smtp.

   Covers: command encode/decode round-trips, AUTH PLAIN (RFC 4616 vector),
   AUTH LOGIN step sequence, full client FSM session trace, RFC 5322 Date
   header formatting, MIME multipart serialization (text/plain + text/html),
   and multiple RCPT TO. *)

structure SmtpTests =
struct
  open Harness

  fun run () =
    let
      val () = section "command encode/decode round-trips"

      val cmds =
        [ Smtp.EHLO "mail.example.com",
          Smtp.HELO "client.local",
          Smtp.AUTH ("PLAIN", "AGFsaWNlAGVjcmV0"),
          Smtp.AUTH ("LOGIN", ""),
          Smtp.MAILFROM "alice@example.com",
          Smtp.MAILFROM "",
          Smtp.RCPTTO "bob@example.com",
          Smtp.DATA,
          Smtp.QUIT,
          Smtp.RSET,
          Smtp.STARTTLS,
          Smtp.NOOP ]

      fun roundTrip name cmd =
        case Smtp.parseCmd (Smtp.encodeCmd cmd) of
            NONE => checkBool name (true, false)
          | SOME cmd' => checkBool name (true, cmd = cmd')

      val () = List.app (fn cmd => roundTrip ("round-trip " ^ Smtp.encodeCmd cmd) cmd) cmds

      val () = checkString "EHLO wire form"
        ("EHLO mail.example.com", Smtp.encodeCmd (Smtp.EHLO "mail.example.com"))
      val () = checkString "MAIL FROM null path"
        ("MAIL FROM:<>", Smtp.encodeCmd (Smtp.MAILFROM "<>"))
      val () = checkString "MAIL FROM brackets added"
        ("MAIL FROM:<alice@example.com>",
         Smtp.encodeCmd (Smtp.MAILFROM "alice@example.com"))
      val () = checkString "RCPT TO brackets added"
        ("RCPT TO:<bob@example.com>",
         Smtp.encodeCmd (Smtp.RCPTTO "bob@example.com"))
      val () = checkString "AUTH LOGIN no initial response"
        ("AUTH LOGIN", Smtp.encodeCmd (Smtp.AUTH ("LOGIN", "")))

      val () = section "reply parsing"

      val () =
        (case Smtp.parseReply "250 OK" of
             SOME { code, text } =>
               (checkInt "250 code" (250, code);
                checkString "250 text" ("OK", text))
           | NONE => checkBool "250 parse" (true, false))
      val () =
        (case Smtp.parseReply "354 Start mail input" of
             SOME { code, ... } => checkInt "354 code" (354, code)
           | NONE => checkBool "354 parse" (true, false))
      val () = checkBool "malformed reply -> NONE"
        (true, Smtp.parseReply "not a reply" = NONE)

      val block = "250-mail.example.com greets you\r\n\
                  \250-PIPELINING\r\n\
                  \250-SIZE 10485760\r\n\
                  \250 AUTH PLAIN LOGIN\r\n"
      val replies = Smtp.splitReplies block
      val () = checkInt "multi-line reply count" (4, List.length replies)
      val () = checkBool "multi-line all 250"
        (true, List.all (fn { code, ... } => code = 250) replies)

      val () = section "AUTH PLAIN (RFC 4616 vector)"

      (* RFC 4616 example: authorization identity empty, authentication
         identity "alice", password "secret" => "\0alice\0secret" Base64'd. *)
      val plain = Smtp.authPlain { user = "alice", pass = "secret" }
      val () = checkString "AUTH PLAIN alice/secret" ("AGFsaWNlAHNlY3JldA==", plain)

      (* Three-field form with explicit authzid. *)
      val plain3 = Smtp.authPlainAs { authzid = "bob", user = "alice", pass = "secret" }
      val () = checkString "AUTH PLAIN bob/alice/secret"
        ("Ym9iAGFsaWNlAHNlY3JldA==", plain3)

      val () = section "AUTH LOGIN step sequence"

      val (uResp, pResp) = Smtp.authLoginResponses { user = "alice", pass = "secret" }
      val () = checkString "LOGIN username response" ("YWxpY2U=", uResp)
      val () = checkString "LOGIN password response" ("c2VjcmV0", pResp)

      val () = section "RFC 5322 Date header"

      (* Monday, 22 Jun 2026, 09:38:00, offset -0700 (PDT). wday 0=Sun..1=Mon. *)
      val dateStr = Smtp.formatDate
        { wday = 1, day = 22, mon = 6, year = 2026,
          hour = 9, min = 38, sec = 0, offsetMin = ~420 }
      val () = checkString "Date header PDT"
        ("Mon, 22 Jun 2026 09:38:00 -0700", dateStr)

      (* UTC offset zero. *)
      val dateUtc = Smtp.formatDate
        { wday = 4, day = 1, mon = 1, year = 2026,
          hour = 0, min = 0, sec = 0, offsetMin = 0 }
      val () = checkString "Date header UTC"
        ("Thu, 01 Jan 2026 00:00:00 +0000", dateUtc)

      (* Positive offset (+0530 IST). *)
      val dateIst = Smtp.formatDate
        { wday = 1, day = 22, mon = 6, year = 2026,
          hour = 22, min = 8, sec = 0, offsetMin = 330 }
      val () = checkString "Date header IST"
        ("Mon, 22 Jun 2026 22:08:00 +0530", dateIst)

      val () = section "MIME multipart serialization"

      val multipartMsg =
        { from = "alice@example.com",
          to = ["bob@example.com"],
          cc = [],
          subject = "Hello",
          date = "Mon, 22 Jun 2026 09:38:00 -0700",
          headers = [],
          body = "",
          parts = [
            { headers = ["Content-Type: text/plain; charset=utf-8"],
              body = "Hello, world!" },
            { headers = ["Content-Type: text/html; charset=utf-8"],
              body = "<p>Hello, world!</p>" }
          ] }
      val wire = Smtp.toString multipartMsg
      val () = checkBool "multipart has MIME-Version"
        (true, String.isSubstring "MIME-Version: 1.0" wire)
      val () = checkBool "multipart has boundary"
        (true, String.isSubstring "boundary=" wire)
      val () = checkBool "multipart has text/plain part"
        (true, String.isSubstring "Content-Type: text/plain" wire)
      val () = checkBool "multipart has text/html part"
        (true, String.isSubstring "Content-Type: text/html" wire)
      val () = checkBool "multipart body present"
        (true, String.isSubstring "Hello, world!" wire)
      val () = checkBool "multipart html present"
        (true, String.isSubstring "<p>Hello, world!</p>" wire)

      val () = section "plain (non-multipart) message"

      val plainMsg =
        { from = "alice@example.com",
          to = ["bob@example.com"],
          cc = [],
          subject = "Hi",
          date = "Mon, 22 Jun 2026 09:38:00 -0700",
          headers = [("X-Custom", "test")],
          body = "Just a test.",
          parts = [] }
      val pwire = Smtp.toString plainMsg
      val () = checkBool "plain has From"
        (true, String.isSubstring "From: alice@example.com" pwire)
      val () = checkBool "plain has To"
        (true, String.isSubstring "To: bob@example.com" pwire)
      val () = checkBool "plain has Subject"
        (true, String.isSubstring "Subject: Hi" pwire)
      val () = checkBool "plain has custom header"
        (true, String.isSubstring "X-Custom: test" pwire)
      val () = checkBool "plain no MIME-Version"
        (true, not (String.isSubstring "MIME-Version" pwire))
      val () = checkBool "plain body present"
        (true, String.isSubstring "Just a test." pwire)

      val () = section "multiple RCPT TO"

      (* Session with three recipients; trace the FSM through RcptTo states. *)
      val session =
        { client = "client.local",
          mech = NONE,
          from = "alice@example.com",
          rcpts = ["bob@example.com", "carol@example.com", "dave@example.com"],
          authOk = false }

      (* Drive from Greeting through to Quit with a synthetic server that
         always answers the expected positive code. *)

      (* Greeting: server says 220 -> send EHLO. *)
      val (s1, c1) = Smtp.step session Smtp.Greeting (SOME { code = 220, text = "ready" })
      val () = checkString "Greeting->Ehlo sends EHLO"
        ("EHLO client.local",
         case c1 of [Smtp.EHLO h] => "EHLO " ^ h | _ => "WRONG")
      val () = checkBool "Greeting->Ehlo state" (true, s1 = Smtp.Ehlo)

      (* Ehlo: 250 -> skip AUTH (mech=NONE) -> send MAIL FROM. *)
      val (s2, c2) = Smtp.step session s1 (SOME { code = 250, text = "OK" })
      val () = checkString "Ehlo->MailFrom sends MAIL FROM"
        ("MAIL FROM:<alice@example.com>",
         case c2 of [Smtp.MAILFROM p] => "MAIL FROM:<" ^ p ^ ">" | _ => "WRONG")
      val () = checkBool "Ehlo->MailFrom state" (true, s2 = Smtp.MailFrom)

      (* MailFrom: 250 -> send RCPT TO for first recipient. *)
      val (s3, c3) = Smtp.step session s2 (SOME { code = 250, text = "OK" })
      val () = checkString "MailFrom->RcptTo sends first RCPT"
        ("RCPT TO:<bob@example.com>",
         case c3 of [Smtp.RCPTTO p] => "RCPT TO:<" ^ p ^ ">" | _ => "WRONG")
      val () = case s3 of Smtp.RcptTo rest =>
                 checkStringList "RcptTo remaining" (["carol@example.com","dave@example.com"], rest)
               | _ => checkBool "MailFrom->RcptTo state" (true, false)

      (* RcptTo #2: 250 -> send next RCPT. *)
      val (s4, c4) = Smtp.step session s3 (SOME { code = 250, text = "OK" })
      val () = checkString "RcptTo->RcptTo sends second RCPT"
        ("RCPT TO:<carol@example.com>",
         case c4 of [Smtp.RCPTTO p] => "RCPT TO:<" ^ p ^ ">" | _ => "WRONG")

      (* RcptTo #3: 250 -> send last RCPT. *)
      val (s5, c5) = Smtp.step session s4 (SOME { code = 250, text = "OK" })
      val () = checkString "RcptTo->RcptTo sends third RCPT"
        ("RCPT TO:<dave@example.com>",
         case c5 of [Smtp.RCPTTO p] => "RCPT TO:<" ^ p ^ ">" | _ => "WRONG")

      (* RcptTo done: 250 -> send DATA. *)
      val (s6, c6) = Smtp.step session s5 (SOME { code = 250, text = "OK" })
      val () = checkBool "RcptTo->Data sends DATA" (true, c6 = [Smtp.DATA])
      val () = checkBool "RcptTo->Data state" (true, s6 = Smtp.Data)

      (* Data: 354 -> enter Body, no command. *)
      val (s7, c7) = Smtp.step session s6 (SOME { code = 354, text = "start" })
      val () = checkBool "Data->Body no command" (true, c7 = [])
      val () = checkBool "Data->Body state" (true, s7 = Smtp.Body)

      (* Body: 250 queued -> send QUIT. *)
      val (s8, c8) = Smtp.step session s7 (SOME { code = 250, text = "queued" })
      val () = checkBool "Body->Quit sends QUIT" (true, c8 = [Smtp.QUIT])
      val () = checkBool "Body->Quit state" (true, s8 = Smtp.Quit)

      (* Quit: 221 bye -> terminal. *)
      val (s9, c9) = Smtp.step session s8 (SOME { code = 221, text = "bye" })
      val () = checkBool "Quit sends QUIT" (true, c9 = [Smtp.QUIT])

      val () = section "AUTH PLAIN full session"

      val authSession =
        { client = "client.local",
          mech = SOME (Smtp.Plain { user = "alice", pass = "secret" }),
          from = "alice@example.com",
          rcpts = ["bob@example.com"],
          authOk = false }

      val (a1, ac1) = Smtp.step authSession Smtp.Greeting (SOME { code = 220, text = "ready" })
      val () = checkBool "auth Greeting->Ehlo" (true, a1 = Smtp.Ehlo)
      val (a2, ac2) = Smtp.step authSession a1 (SOME { code = 250, text = "OK" })
      val () = checkBool "auth Ehlo->Auth/Init state"
        (true, a2 = Smtp.Auth (Smtp.Plain { user = "alice", pass = "secret" }, Smtp.AuthInit))
      val () = checkString "auth sends AUTH PLAIN"
        ("AUTH PLAIN AGFsaWNlAHNlY3JldA==",
         case ac2 of [Smtp.AUTH ("PLAIN", r)] => "AUTH PLAIN " ^ r | _ => "WRONG")
      val (a3, ac3) = Smtp.step authSession a2 (SOME { code = 235, text = "auth ok" })
      val () = checkBool "auth Auth->MailFrom state" (true, a3 = Smtp.MailFrom)
      val () = checkString "auth sends MAIL FROM"
        ("MAIL FROM:<alice@example.com>",
         case ac3 of [Smtp.MAILFROM p] => "MAIL FROM:<" ^ p ^ ">" | _ => "WRONG")

      val () = section "AUTH LOGIN full session"

      val loginSession =
        { client = "client.local",
          mech = SOME (Smtp.Login { user = "alice", pass = "secret" }),
          from = "alice@example.com",
          rcpts = ["bob@example.com"],
          authOk = false }

      val (l1, lc1) = Smtp.step loginSession Smtp.Greeting (SOME { code = 220, text = "ready" })
      val (l2, lc2) = Smtp.step loginSession l1 (SOME { code = 250, text = "OK" })
      val () = checkBool "login Ehlo->Auth/Init"
        (true, l2 = Smtp.Auth (Smtp.Login { user = "alice", pass = "secret" }, Smtp.AuthInit))
      val () = checkString "login sends AUTH LOGIN bare"
        ("AUTH LOGIN",
         case lc2 of [Smtp.AUTH ("LOGIN", "")] => "AUTH LOGIN" | _ => "WRONG")
      (* Server 334 challenge -> respond with Base64(username). *)
      val (l3, lc3) = Smtp.step loginSession l2 (SOME { code = 334, text = "VXNlcm5hbWU6" })
      val () = checkBool "login Auth/Init->Auth/User"
        (true, l3 = Smtp.Auth (Smtp.Login { user = "alice", pass = "secret" }, Smtp.AuthUser))
      val () = checkString "login sends username"
        ("AUTH LOGIN YWxpY2U=",
         case lc3 of [Smtp.AUTH ("LOGIN", r)] => "AUTH LOGIN " ^ r | _ => "WRONG")
      (* Server 334 challenge -> respond with Base64(password). *)
      val (l4, lc4) = Smtp.step loginSession l3 (SOME { code = 334, text = "UGFzc3dvcmQ6" })
      val () = checkBool "login Auth/User->Auth/Pass"
        (true, l4 = Smtp.Auth (Smtp.Login { user = "alice", pass = "secret" }, Smtp.AuthPass))
      val () = checkString "login sends password"
        ("AUTH LOGIN c2VjcmV0",
         case lc4 of [Smtp.AUTH ("LOGIN", r)] => "AUTH LOGIN " ^ r | _ => "WRONG")
      (* Server 235 auth ok -> MAIL FROM. *)
      val (l5, lc5) = Smtp.step loginSession l4 (SOME { code = 235, text = "ok" })
      val () = checkBool "login Auth->MailFrom" (true, l5 = Smtp.MailFrom)

      val () = section "error handling"

      (* A 5xx during MAIL FROM -> Failed + QUIT. *)
      val (e1, ec1) = Smtp.step session Smtp.MailFrom (SOME { code = 550, text = "no such user" })
      val () = checkBool "5xx -> Failed" (true,
        case e1 of Smtp.Failed _ => true | _ => false)
      val () = checkBool "5xx sends QUIT" (true, ec1 = [Smtp.QUIT])

      (* A 220 reply is required at Greeting; a 4xx -> Failed. *)
      val (e2, ec2) = Smtp.step session Smtp.Greeting (SOME { code = 421, text = "not available" })
      val () = checkBool "4xx greeting -> Failed" (true,
        case e2 of Smtp.Failed _ => true | _ => false)
    in
      ()
    end
end
