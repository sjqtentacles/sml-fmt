(* comments.sig

   Puts the comments of a source text back into its re-rendered form.

   The Ast holds no comments, so text printed from it has none. This module
   walks the tokens of both texts side by side and writes each comment next to
   the token it stood next to in the source. *)

signature FMT_COMMENTS =
sig
  (* `printed` must be PpAst's rendering of `source`. Every comment of `source`
     appears once in the result; only the indentation of a comment's second and
     later lines can change. *)
  val restore : { source : string, printed : string } -> string
end
