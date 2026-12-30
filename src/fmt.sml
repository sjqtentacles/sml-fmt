(* fmt.sml - see fmt.sig *)

structure Format :> FORMAT =
struct
  fun string s =
    FmtComments.restore
      { source = s, printed = PpAst.ppProgram (Parser.parseString s) }

  fun file path =
    let
      val ins = TextIO.openIn path
      val s = TextIO.inputAll ins
              handle e => (TextIO.closeIn ins; raise e)
      val () = TextIO.closeIn ins
    in string s end
end
