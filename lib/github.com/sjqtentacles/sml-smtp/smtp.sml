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

  exception Smtp of string

  datatype smtpCmd =
      EHLO of string
    | AUTH of string * string
    | AUTHRESP of string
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

  fun isLineBreakOrNul c = c = #"\r" orelse c = #"\n" orelse c = #"\000"

  (* The index of the first white space, `<` or `>` outside a quoted string, at
     or after i; the size of s if there is none; NONE for an unclosed quote. *)
  fun pathEnd (s, i) =
    let
      val n = String.size s
      fun go (i, quoted) =
        if i >= n then (if quoted then NONE else SOME n)
        else
          case String.sub (s, i) of
              #"\"" => go (i + 1, not quoted)
            | #"\\" => go (if quoted then i + 2 else i + 1, quoted)
            | c =>
                if not quoted
                   andalso (Char.isSpace c orelse c = #"<" orelse c = #">")
                then SOME i else go (i + 1, quoted)
    in go (i, false) end

  (* bracketPath, refusing a path that would not stay inside its brackets. *)
  fun wirePath p =
    let val b = bracketPath p
    in
      if pathEnd (b, 1) = SOME (String.size b - 1) then b
      else raise Smtp "malformed path"
    end

  type param = string * string option

  (* RFC 5321 section 4.1.2: a keyword is letters, digits and inner hyphens; a
     value is one or more characters other than "=", space and controls. *)
  fun okParam (k, v) =
    k <> "" andalso String.sub (k, 0) <> #"-"
    andalso CharVector.all (fn c => c = #"-" orelse Char.isAlphaNum c) k
    andalso
      (case v of
           NONE => true
         | SOME v =>
             v <> "" andalso
             CharVector.all (fn c => c > #" " andalso c <> #"=" andalso c <> #"\127") v)

  fun wireParams ps =
    let
      fun one (p as (k, v)) =
        if not (okParam p) then raise Smtp "malformed parameter"
        else " " ^ k ^ (case v of NONE => "" | SOME v => "=" ^ v)
    in String.concat (List.map one ps) end

  fun wireDomain "" = raise Smtp "empty EHLO/HELO domain"
    | wireDomain h = h

  fun renderCmd cmd =
    case cmd of
        EHLO h => "EHLO " ^ wireDomain h
      | AUTHRESP resp => resp
      | AUTH (mech, "") => "AUTH " ^ mech
      | AUTH (mech, resp) => "AUTH " ^ mech ^ " " ^ resp
      | MAILFROM p => "MAIL FROM:" ^ wirePath p
      | RCPTTO p =>
          (case wirePath p of
               "<>" => raise Smtp "empty forward-path"
             | b => "RCPT TO:" ^ b)
      | DATA => "DATA"
      | QUIT => "QUIT"
      | RSET => "RSET"
      | STARTTLS => "STARTTLS"
      | NOOP => "NOOP"
      | HELO h => "HELO " ^ wireDomain h

  (* A command is one line: a line break in an argument would start another. *)
  fun encodeCmdParams (cmd, params) =
    let
      val () = case (cmd, params) of
                   (_, []) => ()
                 | (MAILFROM _, _) => ()
                 | (RCPTTO _, _) => ()
                 | _ => raise Smtp "only MAIL FROM and RCPT TO take parameters"
      val line = renderCmd cmd ^ wireParams params
    in
      if CharVector.exists isLineBreakOrNul line
      then raise Smtp "line break or NUL in command argument"
      else line
    end

  fun encodeCmd cmd = encodeCmdParams (cmd, [])

  (* "KEYWORD" or "KEYWORD=value" *)
  fun parseParam s =
    let
      val n = String.size s
      fun split i =
        if i >= n then (s, NONE)
        else if String.sub (s, i) = #"=" then
          (String.substring (s, 0, i), SOME (String.extract (s, i + 1, NONE)))
        else split (i + 1)
      val p = split 0
    in if okParam p then SOME p else NONE end

  (* The path and parameters after a "FROM"/"TO" keyword of length n: a colon
     and a non-empty path are required. The path is returned without its angle
     brackets, so "<>", the null path, gives "". *)
  fun pathAfter (arg, n) =
    let
      val rest = trim (String.extract (arg, n, NONE))
      (* the path is s[i, j) and the parameters start at k *)
      fun finish (s, i, j, k) =
        let
          val tail = String.extract (s, k, NONE)
          val words = String.tokens Char.isSpace tail
          val params = List.mapPartial parseParam words
        in
          if (tail = "" orelse Char.isSpace (String.sub (tail, 0)))
             andalso List.length params = List.length words
          then SOME (String.substring (s, i, j - i), params)
          else NONE
        end
    in
      if String.size rest > 0 andalso String.sub (rest, 0) = #":" then
        let
          val s = trim (String.extract (rest, 1, NONE))
          val bracketed = String.isPrefix "<" s
        in
          case pathEnd (s, if bracketed then 1 else 0) of
              NONE => NONE
            | SOME j =>
                if bracketed then
                  if j < String.size s andalso String.sub (s, j) = #">"
                  then finish (s, 1, j, j + 1) else NONE
                else if j = 0 then NONE
                else finish (s, 0, j, j)
        end
      else NONE
    end

  (* Parse the verb (case-insensitive) and dispatch on argument shape. *)
  fun parseCmdParams line =
    let
      val line = trim (stripCr line)
      val (verb, arg) = wordAndRest line
      val v = toLower verb
      fun plain cmd = SOME (cmd, [])
    in
      case v of
          "ehlo" => plain (EHLO arg)
        | "helo" => plain (HELO arg)
        | "data" => plain DATA
        | "quit" => plain QUIT
        | "rset" => plain RSET
        | "starttls" => plain STARTTLS
        | "noop" => plain NOOP
        | "auth" =>
            let val (m, r) = wordAndRest arg
            in if m = "" then NONE
               else plain (AUTH (String.map Char.toUpper m, r)) end
        | "mail" =>
            (* MAIL FROM:<path> [params] -- tolerate "MAIL FROM: <path>" *)
            (case toLower (trim (String.substring (arg, 0,
                          Int.min (4, String.size arg)))) of
                 "from" => Option.map (fn (p, ps) => (MAILFROM p, ps)) (pathAfter (arg, 4))
               | _ => NONE)
        | "rcpt" =>
            (case toLower (trim (String.substring (arg, 0,
                          Int.min (2, String.size arg)))) of
                 "to" =>
                   (case pathAfter (arg, 2) of
                        SOME ("", _) => NONE   (* only MAIL has a null path *)
                      | r => Option.map (fn (p, ps) => (RCPTTO p, ps)) r)
               | _ => NONE)
        | _ => NONE
    end

  fun parseCmd line = Option.map #1 (parseCmdParams line)

  (* ---- Replies ---- *)

  type smtpReply = { code : int, text : string }

  fun parseReply line =
    let
      val line = trim (stripCr line)
    in
      if String.size line < 3 then NONE
      else
        let
          val codeStr = String.substring (line, 0, 3)
          (* The text is optional, and so is the space before it. *)
          val bare = String.size line = 3
          val sep = if bare then #" " else String.sub (line, 3)
          val rest = if bare then "" else String.extract (line, 4, NONE)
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
      (* Drop the empty field after the block's final newline. *)
      val ls =
        case List.rev (lines block) of
            "" :: rest => List.rev rest
          | _ => lines block
      (* `cont` is the code of the preceding line when that line used
         `code-text`, so this one belongs to the same reply. *)
      fun go (_, []) = []
        | go (cont, l :: rest) =
            case parseReply l of
                NONE => raise Smtp "malformed reply line"
              | SOME (r as { code, ... }) =>
                  if Option.getOpt (cont, code) <> code
                  then raise Smtp "reply lines have different codes"
                  else
                    let
                      val l = trim l
                      val more = String.size l > 3 andalso String.sub (l, 3) = #"-"
                    in r :: go (if more then SOME code else NONE, rest) end
    in
      case ls of
          [] => raise Smtp "empty reply block"
        | _ => go (NONE, ls)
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

  (* A deterministic boundary whose delimiter occurs in none of `texts` (the
     preamble and the part bodies), as RFC 2046 section 5.1.1 requires. *)
  fun mkBoundary texts =
    let
      fun try n =
        let
          val b = "----=_part_boundary_"
                  ^ StringCvt.padLeft #"0" 4 (Int.toString n)
        in
          if List.exists (String.isSubstring ("--" ^ b)) texts
          then try (n + 1) else b
        end
    in try 1 end

  fun isWsp c = c = #" " orelse c = #"\t"

  (* Header names are printable ASCII without a colon (RFC 5322 section 2.2). *)
  fun checkName n =
    if n <> "" andalso CharVector.all (fn c => c > #" " andalso c < #"\127"
                                               andalso c <> #":") n
    then () else raise Smtp "malformed header name"

  (* No NUL, and no line break except a fold: CRLF, then white space, then
     something other than white space on the same line. *)
  fun checkValue v =
    let
      val n = String.size v
      fun textAt i =
        i < n andalso (if isWsp (String.sub (v, i)) then textAt (i + 1)
                       else not (isLineBreakOrNul (String.sub (v, i))))
      fun ok i =
        i >= n orelse
        (if String.sub (v, i) = #"\r"
         then i + 2 < n andalso String.sub (v, i + 1) = #"\n"
              andalso isWsp (String.sub (v, i + 2)) andalso textAt (i + 3)
              andalso ok (i + 3)
         else not (isLineBreakOrNul (String.sub (v, i))) andalso ok (i + 1))
    in
      if ok 0 then () else raise Smtp "line break or NUL in header value"
    end

  val maxLine = 998     (* RFC 5322 section 2.1.1, without the CRLF *)
  val foldTarget = 78

  (* Fold one over-long header line by inserting CRLF before white space, so
     that unfolding gives the line back. No break is made before index `from`,
     nor where a line would be left with nothing but white space. *)
  fun foldLine from line =
    let
      val n = String.size line
      fun textAfter i =
        i < n andalso (not (isWsp (String.sub (line, i))) orelse textAfter (i + 1))
      fun canBreak i =
        i > from andalso isWsp (String.sub (line, i))
        andalso not (isWsp (String.sub (line, i - 1))) andalso textAfter i
      (* `best` is the last break seen since `start`, or `start` for none. *)
      fun go (start, best, i, acc) =
        if i >= n then List.rev (String.extract (line, start, NONE) :: acc)
        else if best > start andalso i - start >= foldTarget
        then go (best, best, i, String.substring (line, start, best - start) :: acc)
        else go (start, if canBreak i then i else best, i + 1, acc)
      val ls = go (0, 0, 0, [])
    in
      if List.exists (fn l => String.size l > maxLine) ls
      then raise Smtp "header line too long to fold"
      else String.concatWith "\r\n" ls
    end

  (* Check a header field; fold its value if a line is over the limit. *)
  fun field (n, v) =
    let
      val () = checkName n
      val () = checkValue v
      val ls = String.fields (fn c => c = #"\n") (n ^ ": " ^ v)
      fun fold (_, []) = []
        | fold (from, l :: rest) =
            let val l = stripCr l
            in (if String.size l > maxLine then foldLine from l else l)
               :: fold (0, rest) end
      val whole = String.concatWith "\r\n" (fold (String.size n + 2, ls))
    in (n, String.extract (whole, String.size n + 2, NONE)) end

  (* Build one header line "Name: value" plus CRLF. *)
  fun hdr nv = let val (n, v) = field nv in n ^ ": " ^ v ^ "\r\n" end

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
      val boundary =
        if isMultipart then mkBoundary (#body msg :: List.map #body (#parts msg))
        else ""
      val mimeHeader =
        if isMultipart then
          [ hdr ("MIME-Version", "1.0"),
            hdr ("Content-Type",
                 "multipart/mixed; boundary=\"" ^ boundary ^ "\"") ]
        else []
      val extraHeaders = List.map hdr (#headers msg)
      val headerBlock =
        String.concat (baseHeaders @ mimeHeader @ extraHeaders)
    in
      if isMultipart then
        let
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
                     in field (n, v) end) headers,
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
      (* QUIT is already sent: nothing more to say, whatever the reply. *)
      val quit : smtpState * smtpCmd list = (Quit, [])
    in
      case state of
          Greeting =>
            (* Expect 220 banner; with no reply yet, keep waiting for it. *)
            if not (Option.isSome reply) then (Greeting, [])
            else if isPositive2 code then (Ehlo, [EHLO (#client session)])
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
                     in (Auth (mech, AuthUser), [AUTHRESP u]) end
                   else fail "AUTH LOGIN rejected"
               | (Login _, AuthUser) =>
                   if isPositive3 code then
                     let val (_, p) = authLoginResponses
                       (case mech of Login { user, pass } => { user = user, pass = pass }
                                    | _ => { user = "", pass = "" })
                     in (Auth (mech, AuthPass), [AUTHRESP p]) end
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
