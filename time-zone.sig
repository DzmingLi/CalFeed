signature CAL_FEED_TIME_ZONE =
sig
  type rule
  datatype kind = Standard | Daylight

  type observance = {kind : kind, start : Calendar.Time.localTime,
                     offsetFrom : Calendar.Time.Zone.t, offsetTo : Calendar.Time.Zone.t,
                     names : string list, comments : string list, rule : rule option,
                     rdates : Calendar.Time.localTime list}
  type t = {id : string, observances : observance list,
            lastModified : Calendar.Time.t option}

  val fixed : {id : string, zone : Calendar.Time.Zone.t} -> t
end
