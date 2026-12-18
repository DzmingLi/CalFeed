structure CalFeedEvent :
sig
  include CAL_FEED_EVENT
  val render : t -> string
  val renderOverride : override -> string
end =
struct
  structure DT = CalFeedDateTime
  structure L = CalFeedLine
  structure R = CalFeedRecurrence

  type start = DT.start
  type duration = CalFeedDuration.t
  type rule = R.t
  datatype ending = End of start | Lasts of duration

  type t = {uid : string, stamp : Calendar.Time.t, start : start, finish : ending option,
            summary : string option, description : string option, location : string option,
            url : string option, rule : rule option, rdates : start list,
            exdates : start list}
  datatype range = Single | ThisAndFuture
  type override = {recurrenceId : start, range : range, event : t, cancelled : bool}

  fun finish (End x) = DT.field "DTEND" x
    | finish (Lasts d) = ("DURATION",CalFeedDuration.toString d)

  fun event extra ({uid,stamp,start,finish=stop,summary,description,location,
                    url,rule,rdates,exdates} : t) =
    L.component ("VEVENT",L.header uid stamp @ extra @ [DT.field "DTSTART" start] @
                 L.optional finish stop @ L.optional (L.text "SUMMARY") summary @
                 L.optional (L.text "DESCRIPTION") description @
                 L.optional (L.text "LOCATION") location @
                 L.optional (L.uri "URL") url @
                 L.optional (fn r => ("RRULE",R.toString r)) rule @
                 map (DT.field "RDATE") rdates @ map (DT.field "EXDATE") exdates,[])

  fun render e = event [] e
  fun renderOverride ({recurrenceId,range,event=e,cancelled} : override) =
    let
      val name = case range of Single => "RECURRENCE-ID"
                             | ThisAndFuture => "RECURRENCE-ID;RANGE=THISANDFUTURE"
      val status = if cancelled then [("STATUS","CANCELLED")] else []
    in event (DT.field name recurrenceId :: status) e end
end
