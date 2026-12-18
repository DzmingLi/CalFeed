structure CalFeedRecurrence =
struct
  structure W = Calendar.Weekday
  structure M = Calendar.Month

  datatype until = Date of Calendar.Date.t | DateTime of CalFeedDateTime.t
  datatype limit = Forever | Count of int | Until of until
  datatype day = Every of W.t | Nth of int * W.t
  datatype frequency =
      Daily of W.t list
    | Weekly of W.t option * W.t list
    | Monthly of {monthDays : int list, days : day list, positions : int list}
    | Yearly
    | YearlyIn of {month : M.t, monthDays : int list, days : day list}
  type t = {frequency : frequency, interval : int, limit : limit}

  fun positive field n =
    if n > 0 then ()
    else raise Fail (field ^ " must be positive, got " ^ Int.toString n)

  fun valid bound n = n >= ~bound andalso n <= bound andalso n <> 0
  fun outOfRange field bound n =
    raise Fail
      (field ^ " must be between " ^ Int.toString (~bound) ^ " and " ^
       Int.toString bound ^ " excluding zero, got " ^ Int.toString n)

  fun checkList field bound xs =
    let fun loop (_,[]) = ()
          | loop (i,n::rest) =
              if valid bound n then loop (i+1,rest)
              else outOfRange (field ^ "[" ^ Int.toString i ^ "]") bound n
    in loop (0,xs) end

  fun count n = (positive "Recurrence.count" n; Count n)
  fun nth (n,w) =
    if valid 53 n then Nth (n,w) else outOfRange "Recurrence.nth" 53 n

  fun make field (frequency,interval,limit) : t =
    (positive field interval;
     {frequency=frequency,interval=interval,limit=limit})

  fun daily {interval,days,limit} =
    make "Recurrence.daily interval" (Daily days,interval,limit)
  fun weekly {interval,days,limit} =
    make "Recurrence.weekly interval" (Weekly (NONE,days),interval,limit)
  fun weeklyFrom first {interval,days,limit} =
    make "Recurrence.weeklyFrom interval" (Weekly (SOME first,days),interval,limit)
  fun monthly {interval,monthDays,days,positions,limit} =
    (checkList "Recurrence.monthly monthDays" 31 monthDays;
     if null positions orelse not (null monthDays andalso null days) then ()
     else raise Fail
       "Recurrence.monthly positions require nonempty monthDays or days";
     checkList "Recurrence.monthly positions" 366 positions;
     make "Recurrence.monthly interval"
       (Monthly {monthDays=monthDays,days=days,positions=positions},interval,limit))
  fun yearly {interval,limit} =
    make "Recurrence.yearly interval" (Yearly,interval,limit)
  fun yearlyIn {interval,month,monthDays,days,limit} =
    (checkList "Recurrence.yearlyIn monthDays" 31 monthDays;
     make "Recurrence.yearlyIn interval"
       (YearlyIn {month=month,monthDays=monthDays,days=days},interval,limit))

  fun weekCode W.Mon = "MO" | weekCode W.Tue = "TU" | weekCode W.Wed = "WE"
    | weekCode W.Thu = "TH" | weekCode W.Fri = "FR" | weekCode W.Sat = "SA"
    | weekCode W.Sun = "SU"
  fun signed n = if n < 0 then "-" ^ Int.toString (~n) else Int.toString n
  fun dayCode (Every w) = weekCode w
    | dayCode (Nth (n,w)) = signed n ^ weekCode w

  fun values _ _ [] = ""
    | values name show xs = ";" ^ name ^ "=" ^ String.concatWith "," (map show xs)
  fun selectors (monthDays,days) =
    values "BYMONTHDAY" signed monthDays ^ values "BYDAY" dayCode days
  fun ending Forever = ""
    | ending (Count n) = ";COUNT=" ^ Int.toString n
    | ending (Until (Date d)) = ";UNTIL=" ^ Calendar.Date.toStringIso8601Basic d
    | ending (Until (DateTime dt)) = ";UNTIL=" ^ CalFeedDateTime.toString dt

  fun toString ({frequency,interval,limit} : t) =
    let
      fun prefix name = "FREQ=" ^ name ^
        (if interval = 1 then "" else ";INTERVAL=" ^ Int.toString interval)
      val body = case frequency of
          Daily days => prefix "DAILY" ^ values "BYDAY" weekCode days
        | Weekly (first,days) => prefix "WEEKLY" ^ values "BYDAY" weekCode days ^
            (case first of NONE => "" | SOME day => ";WKST=" ^ weekCode day)
        | Monthly {monthDays,days,positions} =>
            prefix "MONTHLY" ^ selectors (monthDays,days) ^ values "BYSETPOS" signed positions
        | Yearly => prefix "YEARLY"
        | YearlyIn {month,monthDays,days} =>
            prefix "YEARLY" ^ ";BYMONTH=" ^ Int.toString (M.toInt month) ^ selectors (monthDays,days)
    in body ^ ending limit end
end
