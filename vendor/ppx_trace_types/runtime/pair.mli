@@ portable

open! Core

type ('a, 'b) t = 'a * 'b

val%template serializer
  :  here:[%call_pos]
  -> 'a Serializer.t @ p
  -> 'b Serializer.t @ p
  -> ('a, 'b) t Serializer.t @ p
[@@mode p = (portable, nonportable)]

val%template deserializer
  :  here:[%call_pos]
  -> 'a Deserializer.t @ p
  -> 'b Deserializer.t @ p
  -> ('a, 'b) t Deserializer.t @ p
[@@mode p = (portable, nonportable)]
