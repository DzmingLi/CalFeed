structure CalFeedDateTime =
struct
  structure D = Calendar.Date
  structure A = Calendar.Time

  datatype t = Local of A.localTime | UTC of A.t
  datatype start = Date of D.t | DateTime of t | Zoned of string * A.localTime

  fun toString (Local t) = A.localToString t
    | toString (UTC t) = A.toString t

  fun zoned (id,reading) =
    (CalFeedLine.zoneId "CalFeed.zoned TZID" id; Zoned (id,reading))

  fun field name (Date d) = (name ^ ";VALUE=DATE",D.toStringIso8601Basic d)
    | field name (DateTime t) = (name,toString t)
    | field name (Zoned (id,reading)) =
        (name ^ ";TZID=" ^ id,A.localToString reading)
end
