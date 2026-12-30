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

      (* the exact text, which must also be its own formatting *)
      fun checkBoth name (s, expected) =
        (checkGolden name (s, expected);
         checkGolden (name ^ ", again") (expected, expected))

      val () = section "operands keep their parentheses"
      val () = checkBoth "if on the left"
                 ("val x = (if a then 1 else 2) + 3",
                  "val x = ((if a then 1 else 2) + 3)\n")
      val () = checkBoth "case on the right"
                 ("val x = 3 + (case a of b => 2)",
                  "val x = (3 + (case a of b => 2))\n")
      val () = checkBoth "typed fn"
                 ("val x = (fn y => y) : int -> int",
                  "val x = ((fn y => y) : int -> int)\n")
      val () = checkBoth "raise before andalso"
                 ("val x = (raise E) andalso b",
                  "val x = ((raise E) andalso b)\n")
      val () = checkBoth "handle"
                 ("val x = (f y handle E => 1) + 2",
                  "val x = ((f y handle E => 1) + 2)\n")
      val () = checkBoth "typed while"
                 ("val x = (while a do ()) : unit",
                  "val x = ((while a do ()) : unit)\n")
      val () = checkBoth "andalso binds tighter than orelse"
                 ("val x = a orelse b andalso c orelse d",
                  "val x = ((a orelse (b andalso c)) orelse d)\n")

      val () = section "clause bodies and layered patterns"
      val () = checkBoth "case before another clause"
                 ("fun f 0 = (case x of 1 => 2 | _ => 3) | f n = n",
                  "fun f 0 = (case x of 1 => 2 | _ => 3) | f n = n\n")
      val () = checkBoth "fn before another clause"
                 ("fun f 0 = (fn y => y) | f n = g",
                  "fun f 0 = (fn y => y) | f n = g\n")
      val () = checkBoth "handle before another clause"
                 ("fun f 0 = (g () handle E => 1) | f n = n",
                  "fun f 0 = (g () handle E => 1) | f n = n\n")
      val () = checkBoth "as on the right of ::"
                 ("fun f (x :: (r as (y :: _))) = r",
                  "fun f (x :: (r as (y :: _))) = r\n")
      val () = checkBoth "as on the left of ::"
                 ("fun f ((r as (y :: _)) :: x) = r",
                  "fun f ((r as (y :: _)) :: x) = r\n")

      val () = section "op follows the fixity in scope"
      val () = checkBoth "declared infix"
                 ("infix 6 plus fun op plus (a, b) = a + b",
                  "infix 6 plus\nfun op plus (a, b) = (a + b)\n")
      val () = checkBoth "used as an argument"
                 ("infix 6 plus val f = foldl op plus 0",
                  "infix 6 plus\nval f = foldl op plus 0\n")
      val () = checkBoth "not infix after the structure"
                 ("structure S = struct infix 6 plus fun op plus (a, b) = a end fun plus (a, b) = b",
                  "structure S = struct\n  infix 6 plus\n  fun op plus (a, b) = a\nend\nfun plus (a, b) = b\n")
      val () = checkBoth "nonfix"
                 ("nonfix div val x = div (6, 2)",
                  "nonfix div\nval x = div (6, 2)\n")

      val () = section "comments"
      fun lines ls = String.concatWith "\n" ls ^ "\n"
      val () = checkBoth "above, beside and below"
                 (lines ["(* head *)", "", "(* doc *)", "val x=1 (* one *)",
                         "val y=2;(* two *)", "(* end *)"],
                  lines ["(* head *)", "", "(* doc *)", "val x = 1 (* one *)",
                         "val y = 2 (* two *)", "(* end *)"])
      val () = checkBoth "nothing but a comment" ("(* a (* b *) *)", "(* a (* b *) *)\n")
      val () = checkBoth "two declarations on a line"
                 ("val x=1 (* one *) val y=2 (* two *)",
                  "val x = 1 (* one *)\nval y = 2 (* two *)\n")
      val () = checkBoth "inside an expression"
                 ("val x = f (* a *) (b + 1 (* b *)) (* c *)",
                  "val x = f (* a *) (b + 1 (* b *)) (* c *)\n")
      val () = checkBoth "outside added parentheses"
                 ("val x = (* a *) b + 1 (* c *)",
                  "val x = (* a *) (b + 1) (* c *)\n")
      val () = checkBoth "inside a type"
                 ("type t = int (* i *) * string (* s *)",
                  "type t = int (* i *) * string (* s *)\n")
      val () = checkBoth "between arms"
                 (lines ["fun f x = case x of", "  (* none *)", "  0 => 1 (* zero *)",
                         "  (* some *)", "| n => n"],
                  lines ["fun f x = case x of", "    (* none *)", "    0 => 1 (* zero *)",
                         "    (* some *)", "    | n => n"])
      val () = checkBoth "before let"
                 (lines ["fun f x =", "  (* why *)", "  let", "    (* a *)",
                         "    val a = 1", "  in", "    a (* b *)", "    (* c *)", "  end"],
                  lines ["fun f x =", "    (* why *)", "    let", "      (* a *)",
                         "      val a = 1", "    in", "      a (* b *)", "      (* c *)",
                         "    end"])
      val () = checkBoth "in empty blocks"
                 (lines ["structure S = struct (* a *) end", "signature T = sig",
                         "(* b *)", "end"],
                  lines ["structure S = struct (* a *) end", "signature T = sig",
                         "  (* b *)", "end"])
      val () = checkBoth "later lines move with the first"
                 (lines ["structure S = struct", "(* a", "     b", "", "   c *)",
                         "val x = 1 end"],
                  lines ["structure S = struct", "  (* a", "       b", "", "     c *)",
                         "  val x = 1", "end"])
      val () = checkBoth "comment openers in strings"
                 ("val s = \"(* no *)\" (* yes \" *)", "val s = \"(* no *)\" (* yes \" *)\n")
      val () = checkBoth "punned pattern and default fixity"
                 ("infix (* a *) ++ (* b *) val {c (* c *), d} = r",
                  "infix 0 (* a *) ++ (* b *)\nval {c = c (* c *), d = d} = r\n")
      val () = checkBoth "parenthesised number" ("val x = f (~1) (* a *)", "val x = f ~1 (* a *)\n")
      val () = checkBoth "functor argument"
                 ("structure A = F (val x = (1) (* a *)) (* b *)",
                  "structure A = F (struct\n  val x = 1 (* a *)\nend) (* b *)\n")

      val () = checkBoth "nested functor arguments"
                 ("structure A = F (structure B = G (val x = 1) (* B *)) (* A *)",
                  lines ["structure A = F (struct", "  structure B = G (struct",
                         "    val x = 1", "  end) (* B *)", "end) (* A *)"])
      val () = checkBoth "nested functor arguments, closed together"
                 ("structure A = F (structure B = G (val x = (1))) (* A *)",
                  lines ["structure A = F (struct", "  structure B = G (struct",
                         "    val x = 1", "  end)", "end) (* A *)"])

      val () = section "unit as an operand"
      val () = checkBoth "cons" ("val x = () :: xs", "val x = (() :: xs)\n")
      val () = checkBoth "equals" ("val b = (* a *) () = x (* b *)",
                                   "val b = (* a *) (() = x) (* b *)\n")
      val () = checkBoth "typed pattern" ("val () : unit = f x", "val (() : unit) = f x\n")
      val () = checkBoth "sequence"
                 ("val x = let val () = f () in (); g () end",
                  "val x = let\n  val () = f ()\nin\n  ((); g ())\nend\n")
      val () = checkBoth "redundant parentheses" ("val x = (((()))) :: ((a))", "val x = (() :: a)\n")
      val () = checkBoth "punned infix names"
                 ("infix plus val {o, plus (* p *), ...} = r",
                  "infix 0 plus\nval {o = op o, plus = op plus (* p *), ...} = r\n")

      val () = section "an ascription stays at the binding"
      val () = checkBoth "comment after the moved ascription"
                 ("structure S = struct val x = 1 end : T (* S *)\n\nval y = 2",
                  "structure S : T = struct\n  val x = 1\nend (* S *)\n\nval y = 2\n")
      val () = checkBoth "with comments"
                 ("structure S (* a *) :> T (* b *) = struct (* c *) end (* d *)",
                  "structure S (* a *) :> T (* b *) = struct (* c *) end (* d *)\n")
      val () = checkBoth "written after the body"
                 ("structure S = A : T", "structure S : T = A\n")
      val () = checkBoth "nested, with where and and"
                 (lines ["structure S : T where type t = int = struct",
                         "structure U : V = W and X = Y : Z end"],
                  lines ["structure S : T where type t = int = struct",
                         "  structure U : V = W", "  and X : Z = Y", "end"])

      (* every program of the corpus with a numbered comment, set off by each
         kind of white space in turn, before every token *)
      val () = section "a comment before every token"
      fun commented s =
        let
          fun starts (i, acc) =
            if i >= String.size s then Vector.fromList (List.rev acc)
            else starts (i + 1, if String.sub (s, i) = #"\n" then i + 1 :: acc else acc)
          val lineAt = starts (0, [0])
          fun at (i, white) =
            String.concat [String.str (String.sub (white, 0)), "(*#", Int.toString i, "*)",
                           String.str (String.sub (white, 1))]
          fun go (_, prev, []) = [String.extract (s, prev, NONE)]
            | go (i, prev, (_, {lo = {line, col}, ...} : Pos.span) :: rest) =
                let
                  val lo = Vector.sub (lineAt, line) + col
                  val white = List.nth (["  ", " \n", "\n ", "\n\n"], i mod 4)
                in String.substring (s, prev, lo - prev) :: at (i, white)
                   :: go (i + 1, lo, rest) end
        in String.concat (go (0, 0, Lexer.tokenize s)) end
      fun numbers s =
        List.map (fn w => hd (String.fields (fn c => c = #"*") w))
                 (tl (String.fields (fn c => c = #"#") s))
      fun checkAll (name, s) =
        let
          val src = commented s
          val out = fmt src
        in
          check name (numbers out = numbers src andalso fmt out = out
                      andalso Ast.eraseProgram (Parser.parseString out)
                              = Ast.eraseProgram (Parser.parseString s))
        end
      val () = List.app checkAll corpus

      val () = section "character escapes out of range raise Lexer.Lex"
      fun raisesLex s = (ignore (fmt s); false) handle Lexer.Lex _ => true | _ => false
      val () = check "\\999" (raisesLex "val s = \"\\999\"")
      val () = check "\\256 in a character" (raisesLex "val c = #\"\\256\"")
      val () = check "\\^1" (raisesLex "val s = \"\\^1\"")
      val () = checkBoth "\\255" ("val s = \"\\255\"", "val s = \"\\255\"\n")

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
