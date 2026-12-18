structure CalFeedLine =
struct
  local
    fun lineChar c = c = #"\t" orelse (Char.ord c >= 32 andalso Char.ord c <> 127)

    (* Keep private field values out of error messages. *)
    fun checkBytes field allowed s =
      case CharVector.findi (fn (_,c) => not (allowed c)) s of
        NONE => ()
      | SOME (i,c) =>
          let val hex = StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX (Char.ord c))
              val byte = if Char.isPrint c then "'" ^ str c ^ "' (0x" ^ hex ^ ")"
                         else "0x" ^ hex
          in
            raise Fail
              (field ^ " cannot contain " ^ byte ^ " at byte offset " ^ Int.toString i)
          end

    fun escape s =
      String.translate (fn #"\\" => "\\\\" | #"," => "\\," | #";" => "\\;"
                         | #"\n" => "\\n" | c => str c) s
  in
    fun zoneId field id =
      let fun safe c = lineChar c andalso c <> #"\"" andalso c <> #";"
                       andalso c <> #":" andalso c <> #","
      in
        if id = "" then raise Fail (field ^ " must not be empty")
        else checkBytes field safe id
      end

    fun text name s =
      (checkBytes name (fn c => c = #"\n" orelse lineChar c) s; (name,escape s))
    fun uri name s = (checkBytes name lineChar s; (name,s))
  end

  (* Fold at UTF-8 boundaries. The leading space counts toward the 75 bytes. *)
  fun fold (name,value) =
    let
      val s = name ^ ":" ^ value
      fun boundary i =
        if i > 0 andalso Char.ord (String.sub (s,i)) div 64 = 2 then boundary (i-1)
        else i
      fun loop (i,width,acc) =
        if size s - i <= width then
          String.concat (rev ("\r\n" :: String.extract (s,i,NONE) :: acc))
        else
          let val j = boundary (i+width)
          in
            if j <= i then
              raise Fail
                (name ^ " cannot be folded at line byte offset " ^
                 Int.toString (i+width) ^ " because of malformed UTF-8")
            else loop (j,74,"\r\n " :: String.substring (s,i,j-i) :: acc)
          end
    in loop (0,75,[]) end

  fun optional f NONE = [] | optional f (SOME x) = [f x]
  fun header uid stamp = [text "UID" uid,("DTSTAMP",Calendar.Time.toString stamp)]

  fun component (name,properties,children) =
    String.concat ([fold ("BEGIN",name)] @ map fold properties @
                   children @ [fold ("END",name)])
end
