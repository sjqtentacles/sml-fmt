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
      val () = checkGolden "arith without parentheses"
                 ("val y=1+2*3", "val y = 1 + 2 * 3\n")

      (* the exact text, which must also be its own formatting *)
      fun checkBoth name (s, expected) =
        (checkGolden name (s, expected);
         checkGolden (name ^ ", again") (expected, expected))

      val () = section "operands keep the parentheses they need"
      val () = checkBoth "if on the left"
                 ("val x = (if a then 1 else 2) + 3",
                  "val x = (if a then 1 else 2) + 3\n")
      val () = checkBoth "case on the right"
                 ("val x = 3 + (case a of b => 2)",
                  "val x = 3 + (case a of b => 2)\n")
      val () = checkBoth "typed fn"
                 ("val x = (fn y => y) : int -> int",
                  "val x = (fn y => y) : int -> int\n")
      val () = checkBoth "raise before andalso"
                 ("val x = (raise E) andalso b",
                  "val x = (raise E) andalso b\n")
      val () = checkBoth "handle"
                 ("val x = (f y handle E => 1) + 2",
                  "val x = (f y handle E => 1) + 2\n")
      val () = checkBoth "typed while"
                 ("val x = (while a do ()) : unit",
                  "val x = (while a do ()) : unit\n")
      val () = checkBoth "andalso binds tighter than orelse"
                 ("val x = a orelse b andalso c orelse d",
                  "val x = a orelse b andalso c orelse d\n")

      val () = section "parentheses that are needed"
      val () = checkBoth "precedence"
                 ("val a = (a + b) * c - (d - e) - f",
                  "val a = (a + b) * c - (d - e) - f\n")
      val () = checkBoth "arguments"
                 ("val b = f (g x) (h y) (fn z => z)",
                  "val b = f (g x) (h y) (fn z => z)\n")
      val () = checkBoth "right-associative"
                 ("val c = (a :: b) :: c :: d",
                  "val c = (a :: b) :: c :: d\n")
      val () = checkBoth "same precedence on the right"
                 ("val x = \"a\" ^ (\"b\" ^ \"c\")",
                  "val x = \"a\" ^ (\"b\" ^ \"c\")\n")
      val () = checkBoth "comparison of comparisons"
                 ("val t = a < (c < d)",
                  "val t = a < (c < d)\n")
      val () = checkBoth "andalso on the right of andalso"
                 ("val w = a andalso (b andalso c)",
                  "val w = a andalso (b andalso c)\n")
      val () = checkBoth "orelse under andalso"
                 ("val x = (a orelse b) andalso c",
                  "val x = (a orelse b) andalso c\n")
      val () = checkBoth "a function that is applied"
                 ("val v = (fn x => x) 1",
                  "val v = (fn x => x) 1\n")
      val () = checkBoth "declared infix"
                 ("infixr 5 +++\ninfix 7 **\nval l = a +++ b +++ c\nval m = (a +++ b) +++ c\nval n = a + b ** c + (a + b) ** c",
                  "infixr 5 +++\ninfix 7 **\nval l = a +++ b +++ c\nval m = (a +++ b) +++ c\nval n = a + b ** c + (a + b) ** c\n")
      val () = checkBoth "a case before the next arm"
                 ("val u = fn 1 => (case y of 2 => 3 | _ => 4) | _ => 5",
                  "val u = fn 1 => (case y of 2 => 3 | _ => 4) | _ => 5\n")
      val () = checkBoth "patterns"
                 ("fun f (x :: xs) (SOME y) (l as z :: _) (n : int) = x",
                  "fun f (x :: xs) (SOME y) (l as z :: _) (n : int) = x\n")

      val () = section "parentheses that are not needed"
      val () = checkBoth "around a condition"
                 ("val e = if (a) then (b) else (c)",
                  "val e = if a then b else c\n")
      val () = checkBoth "around a whole expression"
                 ("val f = (a + b)",
                  "val f = a + b\n")
      val () = checkBoth "around an argument"
                 ("val b = f (x) ((y)) (g z)",
                  "val b = f x y (g z)\n")
      val () = checkBoth "after raise"
                 ("val g = raise (Fail \"x\")",
                  "val g = raise Fail \"x\"\n")
      val () = checkBoth "around a call that is an operand"
                 ("val h = (f x) + (#1 p)",
                  "val h = f x + #1 p\n")
      val () = checkBoth "around a tuple"
                 ("val i = ((a, b))",
                  "val i = (a, b)\n")
      val () = checkBoth "in a list and a record"
                 ("val r = [(a + b), {c = (d + e)}]",
                  "val r = [a + b, {c = d + e}]\n")
      val () = checkBoth "before handle"
                 ("val p = (f x) handle E => (0)",
                  "val p = f x handle E => 0\n")
      val () = checkBoth "around a case"
                 ("val t = (case x of 1 => 2 | _ => 3)",
                  "val t = case x of 1 => 2 | _ => 3\n")
      val () = checkBoth "in a while"
                 ("val y = while (i < n) do (i := i + 1)",
                  "val y = while i < n do i := i + 1\n")
      val () = checkBoth "in patterns"
                 ("fun f ([]) = (0) | f ((x) :: _) = x\nval g = case l of (x :: _) => x | (SOME y) :: _ => y",
                  "fun f [] = 0 | f (x :: _) = x\nval g = case l of x :: _ => x | SOME y :: _ => y\n")
      val () = checkBoth "none are added"
                 ("val u = fn x => case x of 1 => 2 | _ => case y of 3 => 4 | _ => 5",
                  "val u = fn x => case x of 1 => 2 | _ => case y of 3 => 4 | _ => 5\n")

      val () = section "parentheses of the source that stay"
      val () = checkBoth "around an operand that is an operator expression"
                 ("val j = (a * b) + c - (d div e)",
                  "val j = (a * b) + c - (d div e)\n")
      val () = checkBoth "andalso under orelse"
                 ("val k = (a andalso b) orelse (c andalso d) orelse e",
                  "val k = (a andalso b) orelse (c andalso d) orelse e\n")
      val () = checkBoth "the left of a comparison"
                 ("val t = (a < b) = (c < d)",
                  "val t = (a < b) = (c < d)\n")
      val () = checkBoth "a type"
                 ("val m = (x : int)\nval h = fn (x : int) => x\nval i : int = 1",
                  "val m = (x : int)\nval h = fn (x : int) => x\nval i : int = 1\n")
      val () = checkBoth "a case in the last arm"
                 ("val u = fn 1 => (case y of 2 => 3 | _ => 4) | _ => (case z of _ => 5)",
                  "val u = fn 1 => (case y of 2 => 3 | _ => 4) | _ => (case z of _ => 5)\n")
      val () = checkBoth "after as"
                 ("fun j (l as (x :: _)) = x",
                  "fun j (l as (x :: _)) = x\n")
      val () = checkBoth "an infix pattern that is an operand"
                 ("fun f ((x, y) :: (z :: zs)) = x",
                  "fun f ((x, y) :: (z :: zs)) = x\n")

      val () = section "operators that another file declares"
      val () = checkBoth "an operand"
                 ("val p = (a ++ b) + c - (d ++ e)",
                  "val p = (a ++ b) + c - (d ++ e)\n")
      val () = checkBoth "the function"
                 ("val n = (f ++ g) x",
                  "val n = (f ++ g) x\n")
      val () = checkBoth "an argument"
                 ("val s = x |> (f y) |> g",
                  "val s = x |> (f y) |> g\n")
      val () = checkBoth "op"
                 ("val q = foldl (op ++) z xs\nval r = op ++ (a, b)",
                  "val q = foldl op ++ z xs\nval r = op ++ (a, b)\n")
      val () = checkBoth "op on a name"
                 ("val q = foldl (op plus) z xs",
                  "val q = foldl op plus z xs\n")

      val () = section "found in review"
      val () = checkBoth "equal precedence, mixed associativity: none added"
                 ("infixr 6 ^^\nval s = a ^ b $$ c ^^ d\nval t = (a ^^ b) ^ c ^^ (d ^ e)",
                  "infixr 6 ^^\nval s = a ^ b $$ c ^^ d\nval t = (a ^^ b) ^ c ^^ (d ^ e)\n")
      val () = checkBoth "op on names that a declaration binds"
                 ("fun op dv (a, b) = a\nexception op dv\ndatatype t = op dv of int | Other\nval op dv as y = 1",
                  "fun op dv (a, b) = a\nexception op dv\ndatatype t = op dv of int | Other\nval op dv as y = 1\n")
      val () = checkBoth "a star beside a parenthesis"
                 ("nonfix *\nval x = f ( * (1, 2)) (h, op * )",
                  "nonfix *\nval x = f ( * (1, 2)) (h, op * )\n")
      val () = checkBoth "before handle and before a type"
                 ("val z = (a + b) handle E => 0\nval w = (a andalso b) : bool",
                  "val z = (a + b) handle E => 0\nval w = (a andalso b) : bool\n")
      val () = checkBoth "a case that ends a fun"
                 ("fun f 0 = (case x of 1 => 2) | f n = (case n of _ => 4)",
                  "fun f 0 = (case x of 1 => 2) | f n = (case n of _ => 4)\n")

      val () = section "op, ! and ~"
      val () = checkBoth "no op on a name that is not infix"
                 ("val d = !y + ~ x + (! (!z)) + ~1",
                  "val d = !y + ~x + !(!z) + ~1\n")
      val () = checkBoth "before a symbol or a number"
                 ("val d = ! #1 q + ~ 1",
                  "val d = ! #1 q + ~ 1\n")
      val () = checkBoth "op on an operator"
                 ("val r = (op +) (1, 2) + foldl op * 1 xs",
                  "val r = op + (1, 2) + foldl op * 1 xs\n")
      val () = checkBoth "as an argument"
                 ("val q = map ~ xs",
                  "val q = map ~ xs\n")

      val () = section "record patterns and let bodies"
      val () = checkBoth "short fields"
                 ("fun k {a, b = c, d = d, ...} = a",
                  "fun k {a, b = c, d = d, ...} = a\n")
      val () = checkBoth "several expressions in a let"
                 ("val x = let val a = 1 in (print \"a\"; (print \"b\"); a) end",
                  "val x = let\n  val a = 1\nin\n  print \"a\";\n  print \"b\";\n  a\nend\n")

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
                  "infix 6 plus\nfun op plus (a, b) = a + b\n")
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
      val () = checkBoth "around an operator"
                 ("val x = (* a *) b + 1 (* c *)",
                  "val x = (* a *) b + 1 (* c *)\n")
      val () = checkBoth "inside a type"
                 ("type t = int (* i *) * string (* s *)",
                  "type t = int (* i *) * string (* s *)\n")
      val () = checkBoth "between arms"
                 (lines ["fun f x = case x of", "  (* none *)", "  0 => 1 (* zero *)",
                         "  (* some *)", "| n => n"],
                  lines ["fun f x = case x of", "    (* none *)", "    0 => 1 (* zero *)",
                         "  (* some *)", "  | n => n"])
      val () = checkBoth "before let"
                 (lines ["fun f x =", "  (* why *)", "  let", "    (* a *)",
                         "    val a = 1", "  in", "    a (* b *)", "    (* c *)", "  end"],
                  lines ["fun f x =", "  (* why *)", "  let", "    (* a *)",
                         "    val a = 1", "  in", "    a (* b *)", "    (* c *)",
                         "  end"])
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
      val () = checkBoth "later lines keep their shape at the left edge"
                 (lines ["structure S = struct", "            (* a", "   b", "     c *)",
                         "val x = 1 end"],
                  lines ["structure S = struct", "  (* a", "b", "  c *)", "  val x = 1",
                         "end"])
      val () = checkBoth "comment openers in strings"
                 ("val s = \"(* no *)\" (* yes \" *)", "val s = \"(* no *)\" (* yes \" *)\n")
      val () = checkBoth "punned pattern and default fixity"
                 ("infix (* a *) ++ (* b *) val {c (* c *), d} = r",
                  "infix 0 (* a *) ++ (* b *)\nval {c (* c *), d} = r\n")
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
      val () = checkBoth "cons" ("val x = () :: xs", "val x = () :: xs\n")
      val () = checkBoth "equals" ("val b = (* a *) () = x (* b *)",
                                   "val b = (* a *) () = x (* b *)\n")
      val () = checkBoth "typed pattern" ("val () : unit = f x", "val () : unit = f x\n")
      val () = checkBoth "sequence"
                 ("val x = let val () = f () in (); g () end",
                  "val x = let\n  val () = f ()\nin\n  ();\n  g ()\nend\n")
      val () = checkBoth "redundant parentheses" ("val x = (((()))) :: ((a))", "val x = () :: a\n")
      val () = checkBoth "punned infix names"
                 ("infix plus val {o, plus (* p *), ...} = r",
                  "infix 0 plus\nval {o, plus (* p *), ...} = r\n")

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

      val () = section "blank lines"
      val () = checkBoth "one is kept, more become one"
                 (lines ["", "val a = 1", "val b = 2", "", "val c = 3", "", "  ", "",
                         "val d = 4", "", ""],
                  lines ["val a = 1", "val b = 2", "", "val c = 3", "", "val d = 4"])
      val () = checkBoth "after a semicolon"
                 ("val a = 1;\n\nval b = 2\n\n;val c = 3",
                  "val a = 1\n\nval b = 2\n\nval c = 3\n")
      val () = checkBoth "in blocks"
                 (lines ["signature S = sig", "", "type t", "", "val x : t end",
                         "local val a = 1", "", "val b = 2 in", "val c = 3", "",
                         "val d = 4 end"],
                  lines ["signature S = sig", "", "  type t", "", "  val x : t", "end",
                         "local", "  val a = 1", "", "  val b = 2", "in", "  val c = 3",
                         "", "  val d = 4", "end"])
      val () = checkBoth "between clauses, arms and items"
                 (lines ["fun f 0 = 1", "", "| f n = case n of 1 => 2", "", "| _ => 3",
                         "val x = (a;", "", "b)", "val y = [1,", "", "2]"],
                  lines ["fun f 0 = 1", "", "  | f n = case n of", "        1 => 2", "",
                         "      | _ => 3", "val x =", "  (a;", "", "   b)", "val y =",
                         "  [1,", "", "   2]"])
      val () = checkBoth "but not inside other expressions"
                 ("val x =\n\n  f\n\n  a\n\n  +\n\n  b", "val x =\n  f a + b\n")
      val () = checkBoth "after a structure whose ascription moves"
                 ("structure S = A : T\n\nval x = 1", "structure S : T = A\n\nval x = 1\n")

      val () = section "line breaks of the source"
      val () = checkBoth "clauses"
                 ("fun f 0 = 1\n| f n = n", "fun f 0 = 1\n  | f n = n\n")
      val () = checkBoth "arms and else"
                 (lines ["val x = case a of b => c", "| d => if e then f", "else g"],
                  lines ["val x = case a of", "    b => c", "  | d =>", "      if e then f",
                         "      else g"])
      val () = checkBoth "after = and =>"
                 ("fun f x =\nx\nval g = fn y =>\ny",
                  "fun f x =\n  x\nval g = fn y =>\n  y\n")
      val () = checkBoth "constructors"
                 ("datatype t = A of int\n| B", "datatype t =\n    A of int\n  | B\n")
      val () = checkBoth "an item on every line"
                 ("val x =\n[a,\nb,\nc]\nval y = [a, b,\nc]",
                  "val x =\n  [a,\n   b,\n   c]\nval y = [a, b, c]\n")
      val () = checkBoth "struct under the binding"
                 ("structure S =\nstruct\nval x = 1\nend",
                  "structure S =\nstruct\n  val x = 1\nend\n")
      val () = checkBoth "others are not kept"
                 ("val\nx = f\na\n(b,\nc, d)", "val x = f a (b, c, d)\n")

      val () = section "long lines"
      fun letters n = CharVector.tabulate (n, fn _ => #"a")
      val () = checkBoth "exactly 80 columns"
                 ("val x = f " ^ letters 70, "val x = f " ^ letters 70 ^ "\n")
      val () = checkBoth "one column more"
                 ("val x = f " ^ letters 71, "val x =\n  f " ^ letters 71 ^ "\n")
      val () = checkBoth "an application"
                 ("val result = List.foldl (fn (item, total) => total + weightOf item * countOf item) initialTotal (itemsOf order)",
                  lines ["val result =",
                         "  List.foldl (fn (item, total) => total + weightOf item * countOf item)",
                         "    initialTotal (itemsOf order)"])
      val () = checkBoth "a chain of operators"
                 ("val ready = isConnected client andalso hasCapacity server andalso not (isDraining server) andalso isAllowed user",
                  lines ["val ready =",
                         "  isConnected client",
                         "  andalso hasCapacity server",
                         "  andalso not (isDraining server)",
                         "  andalso isAllowed user"])
      val () = checkBoth "nested calls"
                 ("val lenlo = String.implode (List.tabulate (8, fn i => Char.chr (Word64.toInt (Word64.andb (Word64.>> (bitlen, Word.fromInt (56 - i * 8)), 0wxff)))))",
                  lines ["val lenlo =",
                         "  String.implode",
                         "    (List.tabulate (8, fn i =>",
                         "         Char.chr (Word64.toInt (Word64.andb",
                         "                                   (Word64.>>",
                         "                                      (bitlen, Word.fromInt (56 - i * 8)),",
                         "                                    0wxff)))))"])
      val () = checkBoth "a function whose head does not fit"
                 ("val processAllIncomingRequests = fn Request {method = method, path = path, body = body} => method",
                  lines ["val processAllIncomingRequests =",
                         "  fn Request {method = method, path = path, body = body} => method"])
      val () = checkBoth "if and else if"
                 ("fun classify n = if n < smallestAcceptedValue then reject n else if n > largestAcceptedValue then reject (n - 1) else accept n",
                  lines ["fun classify n =",
                         "  if n < smallestAcceptedValue then reject n",
                         "  else if n > largestAcceptedValue then reject (n - 1)",
                         "  else accept n"])
      val () = checkBoth "a case with handle"
                 ("fun load path = (case readConfiguration path of SOME text => parse text | NONE => defaultConfiguration) handle IO.Io _ => fallback",
                  lines ["fun load path =",
                         "  (case readConfiguration path of",
                         "       SOME text => parse text",
                         "     | NONE => defaultConfiguration) handle IO.Io _ => fallback"])
      val () = checkBoth "a record"
                 ("val options = {timeout = 30, retries = 5, followRedirects = true, userAgent = \"example/1.0\", verify = true}",
                  lines ["val options =", "  {timeout = 30,", "   retries = 5,",
                         "   followRedirects = true,", "   userAgent = \"example/1.0\",",
                         "   verify = true}"])
      val () = checkBoth "small items fill the line"
                 ("val primes = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79, 83, 89]",
                  lines ["val primes =",
                         "  [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71,",
                         "   73, 79, 83, 89]"])
      val () = checkBoth "a type"
                 ("signature S = sig val unfold : ('seed -> ('element * 'seed) option) -> 'seed -> ('element -> 'result) -> 'result list end",
                  lines ["signature S = sig",
                         "  val unfold :",
                         "      ('seed -> ('element * 'seed) option) -> 'seed -> ('element -> 'result)",
                         "      -> 'result list", "end"])
      val () = checkBoth "constructors on lines of their own"
                 ("datatype shape = Circle of real | Rectangle of real * real | Polygon of (real * real) list | Empty",
                  lines ["datatype shape =", "    Circle of real", "  | Rectangle of real * real",
                         "  | Polygon of (real * real) list", "  | Empty"])
      val () = checkBoth "a string stays whole"
                 ("val s = \"" ^ letters 90 ^ "\"",
                  "val s =\n  \"" ^ letters 90 ^ "\"\n")

      val () = section "strings keep their spelling"
      val () = checkBoth "escapes" ("val s = \"\\065\\^A\\u0041\"", "val s = \"\\065\\^A\\u0041\"\n")
      val () = checkBoth "over several lines"
                 (lines ["val s =", "    \"one \\", "    \\two\""],
                  lines ["val s =", "  \"one \\", "  \\two\""])
      val () = checkBoth "over several lines, after ="
                 (lines ["val s = \"one \\", "        \\two\""],
                  lines ["val s = \"one \\", "        \\two\""])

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

      (* Every program of the corpus at several widths, with a line break or a
         blank line at every third token in turn. Narrow widths break the line
         wherever that is allowed. *)
      val () = section "stable at every width"
      fun fmtAt width s =
        let val program = PpAst.mark (PpAst.hints s) (Parser.parseString s)
        in
          FmtLayout.program
            { width = width, program = program,
              pieces = FmtComments.attach { source = s, printed = PpAst.ppMarked program } }
        end
      fun checkWidths (name, s) =
        let
          val tree = Ast.eraseProgram (Parser.parseString s)
          (* the tokens as printed, which are one word each *)
          val words = List.map #text (FmtComments.attach
                        { source = s,
                          printed = PpAst.ppMarked (PpAst.mark (PpAst.hints s)
                                                               (Parser.parseString s)) })
          fun broken k =
            let
              fun go (_, []) = []
                | go (i, w :: ws) =
                    w :: (case (i + k) mod 6 of 0 => "\n" | 3 => "\n\n" | _ => " ")
                    :: go (i + 1, ws)
            in String.concat (go (0, words)) end
          fun stable src width =
            let val out = fmtAt width src
            in fmtAt width out = out
               andalso Ast.eraseProgram (Parser.parseString out) = tree
               andalso List.all (fn l => l = "" orelse not (Char.isSpace
                                           (String.sub (l, String.size l - 1))))
                                (String.fields (fn c => c = #"\n") out)
            end
        in
          check name (List.all (fn src => List.all (stable src) [1, 10, 20, 35, 50, 80, 1000])
                               (s :: List.tabulate (6, broken)))
        end
      val () = List.app checkWidths corpus
      val () = checkWidths ("comment and string of several lines",
                 "val x = f (g ((* a\nb *) h i, j)) \"k \\\n\\l\" (m + n)")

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
