signature CAL_FEED_EVENT =
sig
  eqtype start
  eqtype duration
  type rule

  datatype ending = End of start | Lasts of duration

  type t = {uid : string, stamp : Calendar.Time.t, start : start, finish : ending option,
            summary : string option, description : string option, location : string option,
            url : string option, rule : rule option, rdates : start list,
            exdates : start list}

  datatype range = Single | ThisAndFuture
  type override = {recurrenceId : start, range : range, event : t, cancelled : bool}
end
