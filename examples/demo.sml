(* demo.sml - deterministic `make example` asset for sml-fmt. *)

val messy =
  String.concatWith "\n"
    [ "structure Math=struct"
    , "fun gcd a b=if b=0 then a else gcd b(a mod b)"
    , "val answer=gcd 48 36 end" ]

val () = print "input (messy):\n"
val () = print messy
val () = print "\n\nformatted (Format.string):\n"
val () = print (Format.string messy)
val () = print "idempotent (fmt (fmt x) = fmt x): "
val () = print (if Format.string (Format.string messy) = Format.string messy
                then "yes" else "no")
val () = print "\n"
