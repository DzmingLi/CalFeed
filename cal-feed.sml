structure CalFeed :> CAL_FEED =
struct
  structure DateTime = CalFeedDateTime
  structure Duration = CalFeedDuration
  structure Recurrence = CalFeedRecurrence
  structure Event = CalFeedEvent
  structure Todo = CalFeedTodo
  structure TimeZone = CalFeedTimeZone

  datatype start = datatype DateTime.start
  val zoned = DateTime.zoned
  datatype component = Event of Event.t | Override of Event.override
                     | Todo of Todo.t | TimeZone of TimeZone.t
  type t = {prodId : string, components : component list}

  fun component (Event e) = Event.render e
    | component (Override c) = Event.renderOverride c
    | component (Todo t) = Todo.render t
    | component (TimeZone z) = TimeZone.render z

  fun toString ({prodId,components} : t) =
    CalFeedLine.component
      ("VCALENDAR",[("VERSION","2.0"),CalFeedLine.text "PRODID" prodId],
       map component components)
end
