structure CalFeedDuration :> CAL_FEED_DURATION =
struct
  datatype t = Weeks of int
             | Span of {days : int, hours : int, minutes : int, seconds : int}

  fun requirePositive field n =
    if n > 0 then n
    else raise Fail ("Duration." ^ field ^ " must be positive, got " ^ Int.toString n)

  fun weeks n = Weeks (requirePositive "weeks" n)
  fun days n = Span {days=requirePositive "days" n,hours=0,minutes=0,seconds=0}
  fun hours n = Span {days=0,hours=requirePositive "hours" n,minutes=0,seconds=0}
  fun minutes n = Span {days=0,hours=0,minutes=requirePositive "minutes" n,seconds=0}
  fun seconds n = Span {days=0,hours=0,minutes=0,seconds=requirePositive "seconds" n}

  fun duration {days=0,hours=0,minutes=0,seconds=0} =
        raise Fail "Duration.duration fields cannot all be zero"
    | duration {days,hours,minutes,seconds} =
        let
          fun field name n =
            if n >= 0 then n
            else raise Fail ("Duration.duration " ^ name ^
                             " must be nonnegative, got " ^ Int.toString n)
        in
          Span {days=field "days" days, hours=field "hours" hours,
                minutes=field "minutes" minutes, seconds=field "seconds" seconds}
        end

  fun part (0,_) = ""
    | part (n,unit) = Int.toString n ^ unit
  fun toString (Weeks w) = "P" ^ Int.toString w ^ "W"
    | toString (Span {days,hours,minutes,seconds}) =
        let
          (* RFC 5545 section 3.3.6 requires the 0M in PT1H0M2S. *)
          val clock =
            if hours = 0 andalso minutes = 0 andalso seconds = 0 then ""
            else "T" ^ part (hours,"H") ^
                 (if hours <> 0 andalso minutes = 0 andalso seconds <> 0
                  then "0M" else part (minutes,"M")) ^ part (seconds,"S")
        in "P" ^ part (days,"D") ^ clock end
end
