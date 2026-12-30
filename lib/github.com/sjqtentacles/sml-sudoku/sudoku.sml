(* sudoku.sml

   Implementation of SUDOKU: a 9x9 board over an immutable int vector and a
   deterministic candidate-elimination + MRV backtracking solver. Bit ops on
   candidate sets go through Word (bit v set <=> digit v is taken). *)

structure Sudoku :> SUDOKU =
struct
  val size = 9
  val boxSize = 3
  val ncells = 81

  (* immutable, length 81; 0 = blank, 1..9 = digit *)
  type board = int vector

  val empty : board = Vector.tabulate (ncells, fn _ => 0)

  (* each coordinate is checked: a bad column would alias another row's cell *)
  fun idx (r, c) =
    if r < 0 orelse r >= size orelse c < 0 orelse c >= size then raise Subscript
    else r * size + c
  fun get b r c = Vector.sub (b, idx (r, c))
  fun set b r c v =
    let val i = idx (r, c)
    in
      if v < 0 orelse v > size then raise Domain
      else Vector.update (b, i, v)
    end

  fun clues b = Vector.foldl (fn (v, n) => if v <> 0 then n + 1 else n) 0 b

  (* ---- parsing / rendering ---- *)
  fun fromString s =
    if String.size s <> ncells then NONE
    else
      let
        fun cell ch =
          if ch = #"." orelse ch = #"0" then SOME 0
          else if Char.isDigit ch then SOME (Char.ord ch - Char.ord #"0")
          else NONE
        val cells = List.map cell (String.explode s)
      in
        if List.exists (fn x => x = NONE) cells then NONE
        else SOME (Vector.fromList (List.map valOf cells))
      end

  fun toString b =
    String.implode
      (List.tabulate
         (ncells,
          fn i => let val v = Vector.sub (b, i)
                  in if v = 0 then #"." else Char.chr (Char.ord #"0" + v) end))

  fun pretty b =
    let
      fun cellStr v = if v = 0 then "." else Int.toString v
      fun rowStr r =
        let
          fun grp lo =
            String.concatWith " " (List.tabulate (3, fn k => cellStr (get b r (lo + k))))
        in
          grp 0 ^ " | " ^ grp 3 ^ " | " ^ grp 6
        end
      val sep = "------+-------+------"
      val rows =
        List.tabulate
          (size,
           fn r => rowStr r ^ (if r = 2 orelse r = 5 then "\n" ^ sep else ""))
    in
      String.concatWith "\n" rows ^ "\n"
    end

  (* ---- candidate bitsets via Word ---- *)
  val fullMask : word = 0wx3FE  (* bits 1..9 set *)
  fun bitOf v = Word.<< (0w1, Word.fromInt v)
  fun isSet (m, v) = Word.andb (m, bitOf v) <> 0w0

  fun popcount w =
    let
      fun go (w, n) =
        if w = 0w0 then n
        else go (Word.>> (w, 0w1), n + Word.toInt (Word.andb (w, 0w1)))
    in go (w, 0) end

  (* used-digit mask for the row, column and box containing (r, c) *)
  fun usedMask (arr, r, c) =
    let
      val m = ref 0w0
      fun add v = if v <> 0 then m := Word.orb (!m, bitOf v) else ()
      val () = List.app (fn j => add (Array.sub (arr, r * size + j)))
                        (List.tabulate (size, fn j => j))
      val () = List.app (fn i => add (Array.sub (arr, i * size + c)))
                        (List.tabulate (size, fn i => i))
      val br = (r div boxSize) * boxSize
      val bc = (c div boxSize) * boxSize
      val () =
        List.app
          (fn k =>
             let val rr = br + k div boxSize
                 val cc = bc + k mod boxSize
             in add (Array.sub (arr, rr * size + cc)) end)
          (List.tabulate (size, fn k => k))
    in !m end

  fun candMask (arr, i) =
    Word.andb (Word.notb (usedMask (arr, i div size, i mod size)), fullMask)

  fun candidates b r c =
    if get b r c <> 0 then []
    else
      let
        val arr = Array.tabulate (ncells, fn i => Vector.sub (b, i))
        val m = candMask (arr, idx (r, c))
      in
        List.filter (fn v => isSet (m, v)) (List.tabulate (size, fn k => k + 1))
      end

  (* ---- validity ---- *)
  fun groupOk get1 =
    let
      fun go (k, seen) =
        if k >= size then true
        else
          let val v = get1 k
          in
            if v = 0 then go (k + 1, seen)
            else if isSet (seen, v) then false
            else go (k + 1, Word.orb (seen, bitOf v))
          end
    in go (0, 0w0) end

  fun isValid b =
    let
      fun rowOk r = groupOk (fn c => get b r c)
      fun colOk c = groupOk (fn r => get b r c)
      fun boxOk bx =
        let val br = (bx div boxSize) * boxSize
            val bc = (bx mod boxSize) * boxSize
        in groupOk (fn k => get b (br + k div boxSize) (bc + k mod boxSize)) end
      fun all f = List.all f (List.tabulate (size, fn i => i))
    in
      all rowOk andalso all colOk andalso all boxOk
    end

  fun isComplete b = clues b = ncells andalso isValid b

  (* ---- search ----
     Each step branches on whichever has the fewest alternatives: the candidates
     of one blank cell, or the places left for one digit in one row, column or
     box. No alternatives means a dead end, so a digit with nowhere to go is
     noticed as soon as a cell with no candidate. Ties: cells (lowest index
     first) before digits (rows, then columns, then boxes; ascending digit in a
     unit). Alternatives are tried in ascending digit or cell order.
     Calls `found` on arr at each solution, and stops once it returns true. *)
  fun search (b : board, found : int array -> bool) =
    let
      val arr = Array.array (ncells, 0)
      (* units: rows 0..8, columns 9..17, boxes 18..26 *)
      val nunits = 3 * size
      fun units i =
        let val r = i div size and c = i mod size
        in [r, size + c, 2 * size + (r div boxSize) * boxSize + c div boxSize] end
      fun cellOf (k, j) =
        if k < size then k * size + j
        else if k < 2 * size then j * size + (k - size)
        else
          let val b = k - 2 * size
          in ((b div boxSize) * boxSize + j div boxSize) * size
             + (b mod boxSize) * boxSize + j mod boxSize
          end
      val used = Array.array (nunits, 0w0 : word)   (* digits placed in each unit *)
      fun put (i, v) =
        (Array.update (arr, i, v);
         List.app (fn k => Array.update (used, k, Word.orb (Array.sub (used, k), bitOf v)))
                  (units i))
      fun take (i, v) =
        (Array.update (arr, i, 0);
         List.app (fn k => Array.update (used, k,
                             Word.andb (Array.sub (used, k), Word.notb (bitOf v))))
                  (units i))
      fun maskAt i =
        Word.andb (fullMask, Word.notb
          (List.foldl (fn (k, m) => Word.orb (m, Array.sub (used, k))) 0w0 (units i)))
      fun digits m = List.filter (fn v => isSet (m, v)) (List.tabulate (size, fn k => k + 1))
      (* best is (n, moves): the shortest list of alternative moves so far *)
      fun byCell (i, best as (n, _)) =
        if i >= ncells orelse n <= 1 then best
        else if Array.sub (arr, i) <> 0 then byCell (i + 1, best)
        else
          let val m = maskAt i val cnt = popcount m
          in byCell (i + 1, if cnt < n then (cnt, List.map (fn v => (i, v)) (digits m))
                            else best)
          end
      fun byDigit (k, best as (n, _)) =
        if k >= nunits orelse n <= 1 then best
        else
          let
            val cells =
              List.mapPartial
                (fn j => let val i = cellOf (k, j)
                         in if Array.sub (arr, i) = 0 then SOME (i, maskAt i) else NONE end)
                (List.tabulate (size, fn j => j))
            fun try (v, best as (n, _)) =
              let
                val places = List.filter (fn (_, m) => isSet (m, v)) cells
                val cnt = List.length places
              in if cnt < n then (cnt, List.map (fn (i, _) => (i, v)) places) else best end
            val missing = digits (Word.notb (Array.sub (used, k)))
          in byDigit (k + 1, List.foldl try best missing) end
      fun go () =
        case byDigit (0, byCell (0, (size + 1, []))) of
          (n, moves) =>
            if n > size then found arr    (* no blank cell left *)
            else List.exists (fn (i, v) =>
                   let val () = put (i, v)
                       val stop = go ()
                   in take (i, v); stop end) moves
    in
      Vector.appi (fn (i, v) => if v <> 0 then put (i, v) else ()) b;
      ignore (go ())
    end

  fun freeze arr = Vector.tabulate (ncells, fn i => Array.sub (arr, i))

  (* up to cap solutions, in search order *)
  fun solveAll b cap =
    if cap <= 0 orelse not (isValid b) then []
    else
      let
        val acc = ref ([] : board list)
        val n = ref 0
        val () = search (b, fn arr => (acc := freeze arr :: !acc; n := !n + 1; !n >= cap))
      in List.rev (!acc) end

  fun solve b = case solveAll b 1 of sol :: _ => SOME sol | [] => NONE

  (* count up to cap solutions *)
  fun countSolutions b cap =
    if cap <= 0 orelse not (isValid b) then 0
    else
      let
        val n = ref 0
        val () = search (b, fn _ => (n := !n + 1; !n >= cap))
      in !n end
end
