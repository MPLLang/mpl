(* compareAndSwap on a real ref and on a Real32.real ref.
 * The C codegen emits RefR64_cas and RefR32_cas for these; they used to fail
 * to compile.  Each CAS here runs alone, so whether it swaps depends only on
 * the value in the ref.
 * The CAS compares the bits, as the real-array CAS does: 0.0 and ~0.0 don't
 * match each other.  Real.toString prints both as 0; the sign bit printed
 * after each value tells them apart.
 *)

fun show64 (old, r) =
   print (concat [Real.toString old, " ", Bool.toString (Real.signBit old), " ",
                  Real.toString (!r), " ", Bool.toString (Real.signBit (!r)),
                  "\n"])

fun show32 (old, r) =
   print (concat [Real32.toString old, " ", Bool.toString (Real32.signBit old),
                  " ", Real32.toString (!r), " ",
                  Bool.toString (Real32.signBit (!r)), "\n"])

(* real *)
val r = ref (0.5 : real)
(* the ref holds 0.5: swaps *)
val () = show64 (MLton.Parallel.compareAndSwap r (0.5, 4.5), r)
(* the ref holds 4.5: doesn't swap *)
val () = show64 (MLton.Parallel.compareAndSwap r (0.5, 9.5), r)
(* the expected value read from the ref: swaps *)
val () = show64 (MLton.Parallel.compareAndSwap r (!r, 9.5), r)
(* 0.0 and ~0.0 *)
val z = ref (0.0 : real)
val () = show64 (MLton.Parallel.compareAndSwap z (~0.0, 1.0), z)
val () = show64 (MLton.Parallel.compareAndSwap z (0.0, ~0.0), z)
val () = show64 (MLton.Parallel.compareAndSwap z (0.0, 1.0), z)
val () = show64 (MLton.Parallel.compareAndSwap z (~0.0, 1.0), z)

(* Real32.real *)
val r = ref (0.5 : Real32.real)
val () = show32 (MLton.Parallel.compareAndSwap r (0.5, 4.5), r)
val () = show32 (MLton.Parallel.compareAndSwap r (0.5, 9.5), r)
val () = show32 (MLton.Parallel.compareAndSwap r (!r, 9.5), r)
val z = ref (0.0 : Real32.real)
val () = show32 (MLton.Parallel.compareAndSwap z (~0.0, 1.0), z)
val () = show32 (MLton.Parallel.compareAndSwap z (0.0, ~0.0), z)
val () = show32 (MLton.Parallel.compareAndSwap z (0.0, 1.0), z)
val () = show32 (MLton.Parallel.compareAndSwap z (~0.0, 1.0), z)
