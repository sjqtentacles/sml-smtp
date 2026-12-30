(* demo.sml - SMTP command/reply codec, RFC 5322 message assembly, AUTH PLAIN
   encoding, and a couple of steps through the client FSM with Smtp. All data
   is fixed in-memory; nothing touches the network. *)

structure S = Smtp

val () = print "encodeCmd:\n"
val () = app (fn c => print ("  " ^ S.encodeCmd c ^ "\n"))
  [ S.EHLO "mail.example.com"
  , S.MAILFROM "alice@example.com"
  , S.RCPTTO "bob@example.com"
  ]

val () = print "\nparseCmdParams round-trip:\n"
val line = S.encodeCmdParams (S.MAILFROM "alice@example.com", [("SIZE", SOME "1000")])
val () = print ("  \"" ^ line ^ "\" -> "
                ^ S.encodeCmdParams (valOf (S.parseCmdParams line)) ^ "\n")

val () = print "\nparseReply:\n"
val {code, text} = valOf (S.parseReply "250 OK")
val () = print ("  \"250 OK\" -> code=" ^ Int.toString code ^ " text=\"" ^ text ^ "\"\n")

val () = print "\nsplitReplies on a multi-line block:\n"
val block = "250-first line\r\n250-second line\r\n250 last line\r\n"
val () = app (fn {code, text} =>
                print ("  " ^ Int.toString code ^ " \"" ^ text ^ "\"\n"))
             (S.splitReplies block)

val msg : S.smtpMsg =
  { from = "alice@example.com"
  , to = ["bob@example.com"]
  , cc = []
  , subject = "Hello"
  , date = "Mon, 22 Jun 2026 09:38:00 -0700"
  , headers = []
  , body = "Hi Bob,\r\n\r\nSee you soon.\r\n"
  , parts = []
  }
val () = print "\ntoString of a fixed message:\n"
(* RFC 5322 requires CRLF line endings; shown here with CRLF rendered as LF
   so the raw \r doesn't end up embedded in this file's printed output. *)
val () = print (String.translate (fn #"\r" => "" | c => str c) (S.toString msg))

val () = print "\nformatDate:\n"
val () = print ("  " ^ S.formatDate { wday = 1, day = 22, mon = 6, year = 2026,
                                       hour = 9, min = 38, sec = 0, offsetMin = ~420 } ^ "\n")

val () = print "\nauthPlain:\n"
val () = print ("  " ^ S.authPlain { user = "alice", pass = "s3cr3t" } ^ "\n")

val () = print "\nFSM trace (Greeting -> Ehlo -> MailFrom):\n"
val session : S.session =
  { client = "mail.example.com"
  , mech = NONE
  , from = "alice@example.com"
  , rcpts = ["bob@example.com"]
  , authOk = false
  }
val (s1, cmds1) = S.step session S.Greeting (SOME {code = 220, text = "mail.example.com ready"})
val () = print ("  " ^ S.stateLabel S.Greeting ^ " + 220 -> " ^ S.stateLabel s1
                ^ " sends [" ^ String.concatWith ", " (List.map S.encodeCmd cmds1) ^ "]\n")
val (s2, cmds2) = S.step session s1 (SOME {code = 250, text = "OK"})
val () = print ("  " ^ S.stateLabel s1 ^ " + 250 -> " ^ S.stateLabel s2
                ^ " sends [" ^ String.concatWith ", " (List.map S.encodeCmd cmds2) ^ "]\n")
