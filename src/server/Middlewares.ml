module H = Tiny_httpd
open Common
open Server_common

open struct
  let time_since t = (Mtime_clock.count t |> Mtime.Span.to_float_ns) /. 1e9
end

let trace_middleware : H.Middleware.t =
 fun h req ~resp ->
  let t0 = Mtime_clock.counter () in
  let@ _span = Trace.with_span ~parent:None ~__FILE__ ~__LINE__ "http.handle" in
  Trace.add_data_to_span _span
    [
      "http.path", `String req.path;
      "http.method", `String (H.Meth.to_string req.meth);
    ];
  let resp (response : H.Response.t) =
    let size =
      match response.body with
      | `String s -> [ "body.size", `Int (String.length s) ]
      | `Void -> [ "body.size", `Int 0 ]
      | `Stream _ | `Writer _ -> []
    in
    Trace.add_data_to_span _span
      (size @ [ "http.response.code", `Int response.code ]);
    Opentelemetry.Meter.Instrument.Histogram.record req_duration (time_since t0);
    record_http_class response.code;
    resp response
  in
  try h req ~resp
  with exn ->
    let bt = Printexc.get_raw_backtrace () in
    Opentelemetry_trace.record_exception _span exn bt;
    Opentelemetry.Meter.Instrument.Histogram.record req_duration (time_since t0);
    record_http_class 500;
    Printexc.raise_with_backtrace exn bt

(* token bucket, [capacity] tokens max, refilled at [refill_per_s] per second;
   time is passed explicitly so the same type works with any clock *)
module Bucket : sig
  type t

  val create : capacity:float -> refill_per_s:float -> t
  val try_acquire : now:float -> t -> bool
end = struct
  type t = {
    cap: float;
    rate: float;
    mutable tokens: float;
    mutable last: float;
    mu: Mutex.t;
  }

  let create ~capacity ~refill_per_s =
    {
      cap = capacity;
      rate = refill_per_s;
      tokens = capacity;
      last = 0.;
      mu = Mutex.create ();
    }

  let try_acquire ~now self =
    Mutex.protect self.mu @@ fun () ->
    (* the eio clock is wall time and can step backwards; don't go negative *)
    let dt = max 0. (now -. self.last) in
    self.tokens <- min self.cap (self.tokens +. (dt *. self.rate));
    self.last <- now;
    if self.tokens >= 1. then (
      self.tokens <- self.tokens -. 1.;
      true
    ) else
      false
end

let rate_limiter ~clock ~bucket_of : H.Middleware.t =
 fun h req ~resp ->
  if Bucket.try_acquire ~now:(Eio.Time.now clock) (bucket_of req) then
    h req ~resp
  else (
    (* response bypasses the trace middleware, record the class here *)
    record_http_class 429;
    resp
      (H.Response.make_raw ~code:429
         ~headers:[ "retry-after", "1" ]
         "rate limit exceeded")
  )

(* [Eio.Time.Timeout] turns into a 503; note the handler is only interrupted at
   yield points, CPU-bound work runs to completion *)
let enforce_timeout ~clock ~timeout_s : H.Middleware.t =
 fun h req ~resp ->
  try Eio.Time.with_timeout_exn clock timeout_s @@ fun () -> h req ~resp
  with Eio.Time.Timeout ->
    resp (H.Response.make_raw ~code:503 "request timed out")
