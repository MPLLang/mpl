(* Constant arguments make the inlined << need 3,255 bytes, over a static
 * limit check's 3,072: the compiler failed with "groups empty". Keep one
 * call site; with several, << isn't inlined. *)
val () = print (Int.toString (IntInf.log2 (IntInf.<< (1, 0w25600))) ^ "\n")
