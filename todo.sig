signature CAL_FEED_TODO =
sig
  type start

  type t = {uid : string, stamp : Calendar.Time.t, summary : string option,
            start : start option, due : start option}
end
