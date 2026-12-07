(* Array.copy, ArraySlice.copy and Array.copyVec of 5 or more pointers into an
 * array allocated by a parent task. Each pointer copied is a down-pointer, which
 * must go through the write barrier, or the child's local collections may move
 * or free what the parent's array then points to. Each round the child makes
 * fresh lists, copies them into the parent's array, and allocates enough for its
 * local collections to run before the join; the parent then checks every slot.
 * Then copies from a suspect array (one a child copied into), which go
 * through the read barrier. Last, overlapping copies within one array, both
 * ways, of lists and of elements with both pointer and non-pointer fields.
 *)

val n = 500
val rounds = 20

fun mkList k = [k, k + 1, k + 2]

fun okList k l =
  case l of
    [a, b, c] => a = k andalso b = k + 1 andalso c = k + 2
  | _ => false

fun churn iters =
  let
    fun loop (0, acc) = acc
      | loop (j, acc) = loop (j - 1, acc + List.length (List.tabulate (100, fn x => x + j)))
  in
    loop (iters, 0)
  end

fun copyInto (how, a, r) =
  let
    val b = Array.tabulate (n, fn i => mkList (i * 7 + r))
    val () =
      case how of
        "Array.copy" => Array.copy {src = b, dst = a, di = 0}
      | "ArraySlice.copy" => ArraySlice.copy {src = ArraySlice.full b, dst = a, di = 0}
      | _ => Array.copyVec {src = Array.vector b, dst = a, di = 0}
    val c = churn 20000
  in
    c + List.length (Array.sub (b, n - 1))
  end

fun test how =
  let
    fun round (r, bad) =
      if r > rounds then bad
      else
        let
          val a : int list array = Array.array (n, [])
          val _ = ForkJoin.par (fn () => copyInto (how, a, r), fn () => churn 10)
          val _ = churn 20000
          val bad' = Array.foldli (fn (i, l, k) => if okList (i * 7 + r) l then k else k + 1) 0 a
        in
          round (r + 1, bad + bad')
        end
    val bad = round (1, 0)
  in
    print (how ^ " into a parent's array: "
           ^ (if bad = 0 then "ok" else "WRONG " ^ Int.toString bad) ^ "\n")
  end

val () = List.app test ["Array.copy", "ArraySlice.copy", "Array.copyVec"]

(* copies from a suspect: the child's copy into the parent's array a makes a a
 * suspect; the child then copies from a into its own array, into another of
 * the parent's arrays, and onto a itself, shifted right by 1 *)
fun fromSuspect () =
  let
    fun round (r, bad) =
      if r > rounds then bad
      else
        let
          val a : int list array = Array.array (n, [])
          val c : int list array = Array.array (n, [])
          fun child () =
            let
              val b = Array.tabulate (n, fn i => mkList (i * 7 + r))
              val () = Array.copy {src = b, dst = a, di = 0}
              val own : int list array = Array.array (n, [])
              val () = Array.copy {src = a, dst = own, di = 0}
              val () = Array.copy {src = a, dst = c, di = 0}
              val () = ArraySlice.copy {src = ArraySlice.slice (a, 0, SOME (n - 1)), dst = a, di = 1}
              val bad = Array.foldli (fn (i, l, k) => if okList (i * 7 + r) l then k else k + 1) 0 own
              val x = churn 20000
            in
              if x < 0 then ~1 else bad
            end
          val (badOwn, _) = ForkJoin.par (child, fn () => churn 10)
          val _ = churn 20000
          val badC = Array.foldli (fn (i, l, k) => if okList (i * 7 + r) l then k else k + 1) 0 c
          val badA = Array.foldli (fn (i, l, k) =>
            if okList (Int.max (i - 1, 0) * 7 + r) l then k else k + 1) 0 a
        in
          round (r + 1, bad + badOwn + badC + badA)
        end
    val bad = round (1, 0)
  in
    print ("copies from a suspect: " ^ (if bad = 0 then "ok" else "WRONG " ^ Int.toString bad) ^ "\n")
  end

val () = fromSuspect ()

(* overlapping copies of 7 elements: right by 1 (copied from the end) and left by 1 *)
fun showList l = "[" ^ String.concatWith "," (List.map Int.toString l) ^ "]"
fun showLists a = String.concatWith " " (Array.foldr (fn (l, acc) => showList l :: acc) [] a)

val a = Array.tabulate (8, fn i => [i, i])
val () = ArraySlice.copy {src = ArraySlice.slice (a, 0, SOME 7), dst = a, di = 1}
val () = print ("shift right: " ^ showLists a ^ "\n")
val a = Array.tabulate (8, fn i => [i, i])
val () = ArraySlice.copy {src = ArraySlice.slice (a, 1, NONE), dst = a, di = 0}
val () = print ("shift left: " ^ showLists a ^ "\n")

fun showPairs a =
  String.concatWith " " (Array.foldr (fn ((k, s, l), acc) =>
    "(" ^ Int.toString k ^ "," ^ s ^ "," ^ showList l ^ ")" :: acc) [] a)

val p = Array.tabulate (8, fn i => (i, Int.toString (i * 10), [i]))
val () = ArraySlice.copy {src = ArraySlice.slice (p, 0, SOME 7), dst = p, di = 1}
val () = print ("mixed shift right: " ^ showPairs p ^ "\n")
val p = Array.tabulate (8, fn i => (i, Int.toString (i * 10), [i]))
val () = ArraySlice.copy {src = ArraySlice.slice (p, 1, NONE), dst = p, di = 0}
val () = print ("mixed shift left: " ^ showPairs p ^ "\n")
