(* fmt.sml - see fmt.sig *)

structure Format :> FORMAT =
struct
  val width = 80

  fun string s =
    let
      val program = Parser.parseString s
      val pieces = FmtComments.attach { source = s, printed = PpAst.ppProgram program }
      val out = FmtLayout.program { width = width, program = program, pieces = pieces }
    in
      if Lexer.tokensOnly out = List.map #tok pieces then out
      else raise Fail "Format: tokens differ"
    end

  fun file path =
    let
      val ins = TextIO.openIn path
      val s = TextIO.inputAll ins
              handle e => (TextIO.closeIn ins; raise e)
      val () = TextIO.closeIn ins
    in string s end
end
