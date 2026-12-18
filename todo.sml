structure CalFeedTodo :
sig
  include CAL_FEED_TODO
  val render : t -> string
end =
struct
  structure L = CalFeedLine
  structure DT = CalFeedDateTime

  type start = DT.start
  type t = {uid : string, stamp : Calendar.Time.t, summary : string option,
            start : start option, due : start option}

  fun render ({uid,stamp,start,due,summary} : t) =
    L.component ("VTODO",L.header uid stamp @ L.optional (DT.field "DTSTART") start @
                 L.optional (DT.field "DUE") due @ L.optional (L.text "SUMMARY") summary,[])
end
