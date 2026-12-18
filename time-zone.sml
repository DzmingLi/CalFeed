structure CalFeedTimeZone :
sig
  include CAL_FEED_TIME_ZONE
  val render : t -> string
end =
struct
  structure A = Calendar.Time
  structure L = CalFeedLine
  structure R = CalFeedRecurrence

  type rule = R.t
  datatype kind = Standard | Daylight
  type observance = {kind : kind, start : A.localTime,
                     offsetFrom : A.Zone.t, offsetTo : A.Zone.t,
                     names : string list, comments : string list, rule : rule option,
                     rdates : A.localTime list}
  type t = {id : string, observances : observance list,
            lastModified : A.t option}

  fun offset zone =
    let val minutes = A.Zone.toMinutes zone
        fun two n = StringCvt.padLeft #"0" 2 (Int.toString n)
    in (if minutes < 0 then "-" else "+") ^
       two (abs minutes div 60) ^ two (abs minutes mod 60) end

  fun fixed {id,zone} : t =
    let val () = L.zoneId "TimeZone.fixed TZID" id
        val start = {date=Calendar.Date.date {year=1,month=Calendar.Month.Jan,day=1},
                     time=Calendar.TimeOfDay.time {hour=0,minute=0,second=0}}
        val standard = {kind=Standard,start=start,offsetFrom=zone,offsetTo=zone,
                        names=[],comments=[],rule=NONE,rdates=[]}
    in {id=id,observances=[standard],lastModified=NONE} end

  fun observance ({kind,start,offsetFrom,offsetTo,names,comments,rule,rdates} : observance) =
    let val name = case kind of Standard => "STANDARD" | Daylight => "DAYLIGHT"
    in L.component (name,
         [("DTSTART",A.localToString start),("TZOFFSETFROM",offset offsetFrom),
          ("TZOFFSETTO",offset offsetTo)] @
         map (L.text "TZNAME") names @
         map (L.text "COMMENT") comments @
         L.optional (fn r => ("RRULE",R.toString r)) rule @
         map (fn d => ("RDATE",A.localToString d)) rdates,[]) end

  fun render ({id,observances,lastModified} : t) =
    L.component ("VTIMEZONE",[L.text "TZID" id] @
      L.optional (fn t => ("LAST-MODIFIED",A.toString t)) lastModified,
      map observance observances)
end
