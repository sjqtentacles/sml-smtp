(* smtp.sml

   Implementation of the SMTP signature. Pure codec + state machine; the only
   side effect is in the test harness, never here. *)

structure Smtp :> SMTP =
struct

  (* ---- small string helpers ---- *)

  fun toLower s = String.map Char.toLower s

  (* Strip a single trailing CR (so CRLF and LF both work). *)
  fun stripCr s =
    case String.size s of
        0 => s
      | n =>
          if String.sub (s, n - 1) = #"\r" then String.substring (s, 0, n - 1)
          else s

  (* Split on newlines, dropping a trailing empty line from a final CRLF. *)
  fun lines s =
    let
      val s = stripCr s
    in
      String.fields (fn c => c = #"\n") s
    end

  fun trim s =
    let
      fun dropWhile p [] = []
        | dropWhile p (x :: xs) = if p x then dropWhile p xs else x :: xs
      fun ltrim cs = dropWhile Char.isSpace cs
      fun rtrim [] = []
        | rtrim cs =
            let val rev = List.rev cs
            in List.rev (dropWhile Char.isSpace rev) end
    in
      String.implode (rtrim (ltrim (String.explode s)))
    end

  (* splitAt : string -> int -> string * string   (split at first space >=?) *)
  fun wordAndRest s =
    let
      val s' = trim s
      fun findSpace i =
        if i >= String.size s' then NONE
        else if Char.isSpace (String.sub (s', i)) then SOME i
        else findSpace (i + 1)
    in
      case findSpace 0 of
          NONE => (s', "")
        | SOME i => (String.substring (s', 0, i),
                     trim (String.substring (s', i, String.size s' - i)))
    end

  (* ---- Commands ---- *)

  datatype smtpCmd =
      EHLO of string
    | AUTH of string * string
    | MAILFROM of string
    | RCPTTO of string
    | DATA
    | QUIT
    | RSET
    | STARTTLS
    | NOOP
    | HELO of string

  (* Wrap a path in angle brackets unless it already is, or is the null path. *)
  fun bracketPath p =
    let val p = trim p
    in
      if p = "" then "<>"
      else if String.size p >= 2 andalso String.sub (p, 0) = #"<"
           andalso String.sub (p, String.size p - 1) = #">" then p
      else "<" ^ p ^ ">"
    end

  fun encodeCmd cmd =
    case cmd of
        EHLO h => "EHLO " ^ h
      | AUTH (mech, "") => "AUTH " ^ mech
      | AUTH (mech, resp) => "AUTH " ^ mech ^ " " ^ resp
      | MAILFROM p => "MAIL FROM:" ^ bracketPath p
      | RCPTTO p => "RCPT TO:" ^ bracketPath p
      | DATA => "DATA"
      | QUIT => "QUIT"
      | RSET => "RSET"
      | STARTTLS => "STARTTLS"
      | NOOP => "NOOP"
      | HELO h => "HELO " ^ h

  (* Unwrap angle brackets from a path, returning the inner address. "<>" -> "". *)
  fun unbracket p =
    let val p = trim p
    in
      if String.size p >= 2 andalso String.sub (p, 0) = #"<"
         andalso String.sub (p, String.size p - 1) = #">"
      then String.substring (p, 1, String.size p - 2)
      else p
    end

  (* Parse the verb (case-insensitive) and dispatch on argument shape. *)
  fun parseCmd line =
    let
      val line = trim (stripCr line)
      val (verb, arg) = wordAndRest line
      val v = toLower verb
    in
      case v of
          "ehlo" => SOME (EHLO arg)
        | "helo" => SOME (HELO arg)
        | "data" => SOME DATA
        | "quit" => SOME QUIT
        | "rset" => SOME RSET
        | "starttls" => SOME STARTTLS
        | "noop" => SOME NOOP
        | "auth" =>
            let val (m, r) = wordAndRest arg
            in if m = "" then NONE
               else SOME (AUTH (String.map Char.toUpper m, r)) end
        | "mail" =>
            (* MAIL FROM:<path> -- tolerate "MAIL FROM: <path>" *)
            (case toLower (trim (String.substring (arg, 0,
                          Int.min (4, String.size arg)))) of
                 "from" =>
                   let
                     val rest = trim (String.extract (arg, 4, NONE))
                     val path =
                       if String.size rest > 0 andalso String.sub (rest, 0) = #":"
                       then trim (String.extract (rest, 1, NONE))
                       else rest
                   in SOME (MAILFROM (unbracket path)) end
               | _ => NONE)
        | "rcpt" =>
            (case toLower (trim (String.substring (arg, 0,
                          Int.min (2, String.size arg)))) of
                 "to" =>
                   let
                     val rest = trim (String.extract (arg, 2, NONE))
                     val path =
                       if String.size rest > 0 andalso String.sub (rest, 0) = #":"
                       then trim (String.extract (rest, 1, NONE))
                       else rest
                   in SOME (RCPTTO (unbracket path)) end
               | _ => NONE)
        | _ => NONE
    end

  (* ---- Replies ---- *)

  type smtpReply = { code : int, text : string }

  exception Smtp of string

  fun parseReply line =
    let
      val line = trim (stripCr line)
    in
      if String.size line < 4 then NONE
      else
        let
          val codeStr = String.substring (line, 0, 3)
          val sep = String.sub (line, 3)
          val rest = String.extract (line, 4, NONE)
        in
          if List.all Char.isDigit (String.explode codeStr)
             andalso (sep = #" " orelse sep = #"-")
          then
            let
              val code =
                List.foldl (fn (c, n) => n * 10 + (ord c - ord #"0")) 0
                           (String.explode codeStr)
            in
              if code >= 0 andalso code <= 999
              then SOME { code = code, text = trim rest }
              else NONE
            end
          else NONE
        end
    end

  fun splitReplies block =
    let
      val ls = lines block
      (* The final line uses `code text`; earlier lines use `code-text`. *)
      fun mk ls = List.mapPartial parseReply ls
    in
      case ls of
          [] => raise Smtp "empty reply block"
        | _ => mk ls
    end

  (* ---- RFC 5322 date formatting ---- *)

  local
    val dayNames = Vector.fromList
      ["Sun","Mon","Tue","Wed","Thu","Fri","Sat"]
    val monNames = Vector.fromList
      ["Jan","Feb","Mar","Apr","May","Jun",
       "Jul","Aug","Sep","Oct","Nov","Dec"]
    fun pad2 n =
      if n < 10 then "0" ^ Int.toString n else Int.toString n
    fun signOffset m =
      let
        val sign = if m < 0 then "-" else "+"
        val am = Int.abs m
        val hh = am div 60
        val mm = am mod 60
      in
        sign ^ pad2 hh ^ pad2 mm
      end
  in
  fun formatDate { wday, day, mon, year, hour, min, sec, offsetMin } =
    let
      val wname = Vector.sub (dayNames, wday mod 7)
      val mname = Vector.sub (monNames, (mon - 1) mod 12)
    in
      String.concatWith " "
        [ wname ^ ",",
          pad2 day,
          mname,
          Int.toString year,
          String.concatWith ":" [pad2 hour, pad2 min, pad2 sec],
          signOffset offsetMin ]
    end
  end

  (* ---- MIME parts / message assembly ---- *)

  type mimePart = { headers : string list, body : string }

  type smtpMsg =
    { from    : string,
      to      : string list,
      cc      : string list,
      subject : string,
      date    : string,
      headers : (string * string) list,
      body    : string,
      parts   : mimePart list }

  (* Base64 of a fixed 16-byte boundary suffix. We generate a deterministic
     boundary string; uniqueness within a message is all that's required. *)
  fun mkBoundary () =
    "----=_part_boundary_0001"

  (* Build one header line "Name: value" plus CRLF. *)
  fun hdr (n, v) = n ^ ": " ^ v ^ "\r\n"

  fun toString (msg : smtpMsg) =
    let
      val toLine =
        case #to msg of
            [] => []
          | xs => [hdr ("To", String.concatWith ", " xs)]
      val ccLine =
        case #cc msg of
            [] => []
          | xs => [hdr ("Cc", String.concatWith ", " xs)]
      val baseHeaders =
        [ hdr ("Date", #date msg),
          hdr ("From", #from msg) ]
        @ toLine
        @ ccLine
        @ [ hdr ("Subject", #subject msg) ]
      val isMultipart = not (List.null (#parts msg))
      val mimeHeader =
        if isMultipart then
          [ hdr ("MIME-Version", "1.0"),
            hdr ("Content-Type",
                 "multipart/mixed; boundary=\"" ^ mkBoundary () ^ "\"") ]
        else []
      val extraHeaders = List.map hdr (#headers msg)
      val headerBlock =
        String.concat (baseHeaders @ mimeHeader @ extraHeaders)
    in
      if isMultipart then
        let
          val boundary = mkBoundary ()
          (* Convert mimePart to Multipart.part shape. *)
          val parts =
            List.map
              (fn ({ headers, body } : mimePart) =>
                { headers = List.map (fn h =>
                     let
                       (* Split "Name: value" at the colon. *)
                       val h' = trim h
                       val (n, v) =
                         case CharVector.findi (fn (_, c) => c = #":") h' of
                             NONE => (h', "")
                           | SOME (i, _) =>
                               (trim (String.substring (h', 0, i)),
                                trim (String.extract (h', i + 1, NONE)))
                     in (n, v) end) headers,
                  body = body })
              (#parts msg)
          val multipartBody = Multipart.build
            { boundary = boundary, parts = parts }
          val preamble =
            if #body msg = "" then ""
            else #body msg ^ "\r\n"
        in
          headerBlock ^ "\r\n" ^ preamble ^ multipartBody
        end
      else
        headerBlock ^ "\r\n" ^ #body msg
    end

  (* ---- AUTH helpers ---- *)

  fun b64 s = Base64.encode s

  fun authPlain { user, pass } =
    (* Two-field form: \0user\0pass *)
    b64 ("\000" ^ user ^ "\000" ^ pass)

  fun authPlainAs { authzid, user, pass } =
    b64 (authzid ^ "\000" ^ user ^ "\000" ^ pass)

  fun authLoginResponses { user, pass } =
    (b64 user, b64 pass)

  (* ---- Client FSM ---- *)

  datatype smtpState =
      Greeting
    | Ehlo
    | Auth of authMech * authStep
    | MailFrom
    | RcptTo of string list
    | Data
    | Body
    | Quit
    | Failed of string

  and authMech =
      Plain of { user : string, pass : string }
    | Login  of { user : string, pass : string }

  and authStep =
      AuthInit
    | AuthUser
    | AuthPass

  type session =
    { client   : string,
      mech     : authMech option,
      from     : string,
      rcpts    : string list,
      authOk   : bool
    }

  fun stateLabel s =
    case s of
        Greeting => "Greeting"
      | Ehlo => "Ehlo"
      | Auth (_, AuthInit) => "Auth/Init"
      | Auth (_, AuthUser) => "Auth/User"
      | Auth (_, AuthPass) => "Auth/Pass"
      | MailFrom => "MailFrom"
      | RcptTo _ => "RcptTo"
      | Data => "Data"
      | Body => "Body"
      | Quit => "Quit"
      | Failed _ => "Failed"

  (* Classify a reply code. *)
  fun isPositive2 code = code >= 200 andalso code < 300
  fun isPositive3 code = code >= 300 andalso code < 400
  fun isTransient code = code >= 400 andalso code < 500  (* 4xx *)
  fun isPermanent code = code >= 500 andalso code < 600  (* 5xx *)

  fun codeOf (SOME (r : smtpReply)) = #code r
    | codeOf NONE = ~1

  (* The next state when the current step's expected positive reply arrives. *)
  fun afterEhlo (session : session) =
    case #mech session of
        NONE => MailFrom
      | SOME m => Auth (m, AuthInit)

  fun step (session : session) state reply =
    let
      val code = codeOf reply
      fun fail (msg : string) : smtpState * smtpCmd list = (Failed msg, [QUIT])
      val quit : smtpState * smtpCmd list = (Quit, [QUIT])
    in
      case state of
          Greeting =>
            (* Expect 220 banner. *)
            if isPositive2 code then (Ehlo, [EHLO (#client session)])
            else fail "greeting not 220"

        | Ehlo =>
            (* Expect 250 (possibly multi-line; caller aggregates). *)
            if isPositive2 code then
              (afterEhlo session,
               case #mech session of
                   NONE => [MAILFROM (#from session)]
                 | SOME (Plain { user, pass }) =>
                     [AUTH ("PLAIN", authPlain { user = user, pass = pass })]
                 | SOME (Login _) =>
                     [AUTH ("LOGIN", "")])
            else fail "EHLO rejected"

        | Auth (mech, step') =>
            (case (mech, step') of
                 (Plain _, AuthInit) =>
                   (* AUTH PLAIN with initial response: expect 235. *)
                   if isPositive2 code then (MailFrom, [MAILFROM (#from session)])
                   else fail "AUTH PLAIN failed"
               | (Login _, AuthInit) =>
                   (* Sent "AUTH LOGIN", expect 334 challenge. *)
                   if isPositive3 code then
                     let val (u, _) = authLoginResponses
                       (case mech of Login { user, pass } => { user = user, pass = pass }
                                    | _ => { user = "", pass = "" })
                     in (Auth (mech, AuthUser), [AUTH ("LOGIN", u)]) end
                   else fail "AUTH LOGIN rejected"
               | (Login _, AuthUser) =>
                   if isPositive3 code then
                     let val (_, p) = authLoginResponses
                       (case mech of Login { user, pass } => { user = user, pass = pass }
                                    | _ => { user = "", pass = "" })
                     in (Auth (mech, AuthPass), [AUTH ("LOGIN", p)]) end
                   else fail "AUTH LOGIN user rejected"
               | (Login _, AuthPass) =>
                   if isPositive2 code then (MailFrom, [MAILFROM (#from session)])
                   else fail "AUTH LOGIN pass rejected"
               | _ => fail "inconsistent auth state")

        | MailFrom =>
            if isPositive2 code then
              (case #rcpts session of
                   [] => fail "no recipients"
                 | r :: rest => (RcptTo rest, [RCPTTO r]))
            else fail "MAIL FROM rejected"

        | RcptTo remaining =>
            if isPositive2 code then
              (case remaining of
                   [] => (Data, [DATA])
                 | r :: rest => (RcptTo rest, [RCPTTO r]))
            else fail "RCPT TO rejected"

        | Data =>
            (* Expect 354 "start mail input". *)
            if isPositive3 code then (Body, [])
            else fail "DATA not accepted"

        | Body =>
            (* Expect 250 "queued". *)
            if isPositive2 code then (Quit, [QUIT])
            else fail "message body rejected"

        | Quit => quit

        | Failed _ => quit
    end

end
