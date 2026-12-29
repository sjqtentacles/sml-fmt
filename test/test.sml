(* test.sml - sml-fmt idempotence property `fmt (fmt x) = fmt x`.

   The RED vector set: over a corpus of small programs, formatting twice equals
   formatting once. We also pin a couple of exact renderings and confirm the
   output is newline-terminated. *)

structure Tests =
struct
  open Harness

  fun fmt s = Format.string s

  fun checkIdem name s =
    (let
       val once = fmt s
       val twice = fmt once
     in
       if once = twice then check name true
       else (print ("    --- pass 1 ---\n" ^ once
                    ^ "\n    --- pass 2 ---\n" ^ twice ^ "\n");
             check name false)
     end)
    handle e => (print ("    EXN: " ^ exnMessage e ^ "\n"); check name false)

  fun checkGolden name (s, expected) =
    (let val got = fmt s
     in if got = expected then check name true
        else (print ("    expected:\n" ^ expected ^ "\n    got:\n" ^ got ^ "\n");
              check name false)
     end)
    handle e => (print ("    EXN: " ^ exnMessage e ^ "\n"); check name false)

  val corpus : (string * string) list =
    [ ("val", "val   x=1")
    , ("arith", "val y = 1+2*3-4")
    , ("list", "val xs=[1,2,3]")
    , ("tuple", "val t=(1,2,3)")
    , ("record", "val r={a=1,b=2}")
    , ("fn", "val f=fn x=>x+1")
    , ("if", "val m=if a<b then b else a")
    , ("case", "val r=case xs of []=>0|y::ys=>1+length ys")
    , ("let", "val z=let val a=1 val b=2 in a+b end")
    , ("fun", "fun fact 0=1|fact n=n*fact(n-1)")
    , ("datatype", "datatype 'a tree=Leaf|Node of 'a tree*'a*'a tree")
    , ("type", "type 'a pair='a*'a")
    , ("exception", "exception Bad of string")
    , ("handle", "val z=f x handle Empty=>0")
    , ("structure",
       "structure S=struct val x=1 fun id y=y end")
    , ("signature", "signature ORD=sig type t val compare:t*t->order end")
    , ("functor", "functor F(X:ORD)=struct type t=X.t end")
    , ("local", "local val s=42 in fun get()=s end")
    , ("infix", "val plus=fn(a,b)=>a+b infix 6 plus val r=3 plus 4")
    , ("nested",
       "fun map f xs=case xs of []=>[]|x::r=>f x::map f r")
    , ("bigprog",
       String.concatWith "\n"
         [ "structure Calc ="
         , "struct"
         , "datatype expr = Num of int | Add of expr * expr | Mul of expr * expr"
         , "fun eval e ="
         , "  case e of"
         , "      Num n => n"
         , "    | Add (a, b) => eval a + eval b"
         , "    | Mul (a, b) => eval a * eval b"
         , "end" ]) ]

  fun runAll () =
    let
      val () = section "format idempotence: fmt (fmt x) = fmt x"
      val () = List.app (fn (nm, s) => checkIdem ("idem: " ^ nm) s) corpus

      val () = section "exact renderings"
      val () = checkGolden "trims + canonicalises" ("val   x=1", "val x = 1\n")
      val () = checkGolden "fully parenthesised arith"
                 ("val y=1+2*3", "val y = (1 + (2 * 3))\n")

      val () = section "output shape"
      val () = check "newline-terminated"
                 (let val s = fmt "val x = 1"
                  in String.size s > 0
                     andalso String.sub (s, String.size s - 1) = #"\n"
                  end)
      val () = checkRaises "malformed raises" (fn () => fmt "val x = (")

      val () = section "file"
      (* A directory is a path that fails when opened or when read, depending
         on the system. Open descriptors are counted through /dev/fd; where
         that does not exist both counts are 0. *)
      fun openFds () =
        let
          val d = OS.FileSys.openDir "/dev/fd"
          fun count n =
            case OS.FileSys.readDir d of NONE => n | SOME _ => count (n + 1)
        in count 0 before OS.FileSys.closeDir d end
        handle OS.SysErr _ => 0
      fun failingReads 0 = true
        | failingReads n =
            ((ignore (Format.file "."); false) handle _ => true)
            andalso failingReads (n - 1)
      val before' = openFds ()
      val () = check "unreadable file raises" (failingReads 20)
      val () = check "unreadable file leaves no descriptor open"
                 (openFds () <= before')
      val () = checkRaises "missing file raises"
                 (fn () => Format.file "no/such/file.sml")
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
