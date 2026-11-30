open! Core

let time_span_hum span =
  Time_ns.Span.(round_towards_zero span ~to_multiple_of:second)
  |> Time_ns.Span.(max second)
  |> Time_ns.Span.to_short_string
;;

let local_zone_or_utc () =
  try force Timezone.local, "" with
  | _ -> Timezone.utc, " UTC"
;;

let date_hum time =
  let zone, utc_suffix = local_zone_or_utc () in
  let date = Time_ns.to_date time ~zone in
  [%string
    "%{Date.day date#Int} %{Date.month date#Month} %{Date.year date#Int}%{utc_suffix}"]
;;

let date_time_hum time =
  let zone, utc_suffix = local_zone_or_utc () in
  let date, ofday = Time_ns.to_date_ofday time ~zone in
  let { Time_ns.Span.Parts.hr; min; _ } = Time_ns.Ofday.to_parts ofday in
  let ofday = sprintf "%02d:%02d" hr min in
  [%string
    "%{Date.day date#Int} %{Date.month date#Month} %{Date.year date#Int} \
     %{ofday}%{utc_suffix}"]
;;

let time_hum ~now time =
  let span = Time_ns.abs_diff time now in
  if Time_ns.Span.(of_day 7. < span)
  then date_hum time
  else if Time_ns.Span.(abs span < Time_ns.Span.second)
  then "now"
  else if Time_ns.( < ) time now
  then [%string "%{time_span_hum span} ago"]
  else [%string "in %{time_span_hum span}"]
;;
