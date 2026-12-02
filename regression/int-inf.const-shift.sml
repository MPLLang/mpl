(* An IntInf operation with constant arguments, whose result is too large to
 * be folded into a constant.  With a single call site, IntInf.<< is inlined
 * and its bytesNeeded argument is folded, so the C call allocates a
 * statically known amount: 3,255 bytes here, over the 3,072 that one
 * statically sized limit check may cover (by 183 bytes, so that a small
 * change in either doesn't hide the bug).  The compiler used to fail with
 * "LimitCheck.restrictAllocInBlock: groups empty".  The amount fits in one
 * heap block of 4K.  (With four call sites the program compiled even without
 * the fix, presumably because << was not inlined.)
 *)
val () = print (Int.toString (IntInf.log2 (IntInf.<< (1, 0w25600))) ^ "\n")
