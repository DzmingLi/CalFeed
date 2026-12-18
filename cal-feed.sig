signature CAL_FEED_DURATION =
sig
  eqtype t
  (* Fields are nonnegative and at least one must be positive. *)
  val weeks : int -> t
  val days : int -> t
  val hours : int -> t
  val minutes : int -> t
  val seconds : int -> t
  val duration : {days : int, hours : int, minutes : int, seconds : int} -> t
  val toString : t -> string
end

signature CAL_FEED =
sig
  structure DateTime :
  sig
    datatype t = Local of Calendar.Time.localTime | UTC of Calendar.Time.t
    val toString : t -> string
  end

  structure Duration : CAL_FEED_DURATION

  structure Recurrence :
  sig
    eqtype t
    datatype until = Date of Calendar.Date.t | DateTime of DateTime.t
    eqtype limit
    val Forever : limit
    val Until : until -> limit
    (* The count includes the first occurrence. *)
    val count : int -> limit

    eqtype day
    val Every : Calendar.Weekday.t -> day
    (* Ordinals range from ~53 to 53, excluding zero. *)
    val nth : int * Calendar.Weekday.t -> day

    val daily : {interval : int, days : Calendar.Weekday.t list, limit : limit} -> t
    val weekly : {interval : int, days : Calendar.Weekday.t list, limit : limit} -> t
    val weeklyFrom : Calendar.Weekday.t ->
                     {interval : int, days : Calendar.Weekday.t list, limit : limit} -> t
    val monthly : {interval : int, monthDays : int list, days : day list,
                   positions : int list, limit : limit} -> t
    val yearly : {interval : int, limit : limit} -> t
    val yearlyIn : {interval : int, month : Calendar.Month.t, monthDays : int list,
                    days : day list, limit : limit} -> t
    val toString : t -> string
  end

  eqtype start
  val Date : Calendar.Date.t -> start
  val DateTime : DateTime.t -> start
  (* zoned and TimeZone.fixed require a nonempty, unquoted TZID. *)
  val zoned : string * Calendar.Time.localTime -> start

  structure Event : CAL_FEED_EVENT
    where type start = start
      and type duration = Duration.t
      and type rule = Recurrence.t

  structure Todo : CAL_FEED_TODO
    where type start = start

  structure TimeZone : CAL_FEED_TIME_ZONE where type rule = Recurrence.t

  datatype component = Event of Event.t | Override of Event.override
                     | Todo of Todo.t | TimeZone of TimeZone.t
  type t = {prodId : string, components : component list}
  val toString : t -> string
end
