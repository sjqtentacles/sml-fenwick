(* fenwick.sml - Fenwick tree (BIT) + lazy segment tree.

   Both are immutable binary trees. An update rebuilds only the O(log n) nodes
   on the paths it touches and shares the rest, so trees are persistent
   values. *)

structure Fenwick :> FENWICK =
struct

  (* ---------------------------------------------------------------- *)
  structure Bit =
  struct
    (* The Fenwick array laid out as a tree. Node (w, s, l, r) covers a run of
       indices: l holds the first w of them (w a power of two), s is the sum of
       l, and r holds the rest. The top-level right spine splits n into powers
       of two, largest first, and ends in Nil; below it every tree is full. The
       sums s are exactly the entries of the classic array. *)
    datatype tree =
        Nil
      | Leaf of int
      | Node of int * int * tree * tree

    type t = { n : int, root : tree }

    fun size ({ n, ... } : t) = n

    (* acc + sum of a tree, reading only its right spine *)
    fun addSum (Nil, acc) = acc
      | addSum (Leaf v, acc) = acc + v
      | addSum (Node (_, s, _, r), acc) = addSum (r, acc + s)

    (* tree over f 0 .. f (n - 1), in O(n) *)
    fun build (n, f) =
      let
        fun node (w, l, r) = Node (w, addSum (l, 0), l, r)
        fun full (lo, w) =
          if w = 1 then Leaf (f lo)
          else
            let
              val h = w div 2
              val l = full (lo, h)
            in node (h, l, full (lo + h, h)) end
        (* w: a power of two, at least the largest one <= n - lo *)
        fun spine (lo, w) =
          if lo = n then Nil
          else if w > n - lo then spine (lo, w div 2)
          else
            let val l = full (lo, w)
            in node (w, l, spine (lo + w, w)) end
        fun top w = if w > n div 2 then w else top (w * 2)
      in { n = n, root = spine (0, top 1) } end

    fun make n = if n < 0 then raise Subscript else build (n, fn _ => 0)

    fun fromList xs =
      let val v = Vector.fromList xs
      in build (Vector.length v, fn i => Vector.sub (v, i)) end

    (* sum of [0..i]; the low-order blocks are added first *)
    fun prefixSum ({ n, root } : t) i =
      let
        fun go (Nil, _) = 0
          | go (Leaf v, _) = v
          | go (Node (w, s, l, r), i) =
              if i < w - 1 then go (l, i)
              else if i = w - 1 then s
              else go (r, i - w) + s
      in
        if i < 0 then 0
        else if i >= n then raise Subscript
        else go (root, i)
      end

    fun rangeSum (t as { n, ... } : t) lo hi =
      if hi < lo then 0
      else if lo < 0 orelse hi >= n then raise Subscript
      else prefixSum t hi - prefixSum t (lo - 1)

    fun get ({ n, root } : t) i =
      let
        fun go (Nil, _) = raise Subscript
          | go (Leaf v, _) = v
          | go (Node (w, _, l, r), i) = if i < w then go (l, i) else go (r, i - w)
      in if i < 0 orelse i >= n then raise Subscript else go (root, i) end

    fun total (t as { n, ... } : t) = prefixSum t (n - 1)

    fun update ({ n, root } : t) i delta =
      let
        fun go (Nil, _) = raise Subscript
          | go (Leaf v, _) = Leaf (v + delta)
          | go (Node (w, s, l, r), i) =
              if i < w then Node (w, s + delta, go (l, i), r)
              else Node (w, s, l, go (r, i - w))
      in
        if i < 0 orelse i >= n then raise Subscript
        else { n = n, root = go (root, i) }
      end

    fun set t i v = update t i (v - get t i)

    fun toList ({ root, ... } : t) =
      let
        fun go (Nil, acc) = acc
          | go (Leaf v, acc) = v :: acc
          | go (Node (_, _, l, r), acc) = go (l, go (r, acc))
      in go (root, []) end

    (* smallest 0-based index whose prefix sum >= target (non-negative data). *)
    fun lowerBound ({ root, ... } : t) target =
      let
        (* pos = count of elements known to have cumulative sum < target *)
        fun go (Node (w, s, l, r), pos, need) =
              if s < need then go (r, pos + w, need - s) else go (l, pos, need)
          | go (_, pos, _) = pos
      in if target <= 0 then 0 else go (root, 0, target) end
  end

  (* ---------------------------------------------------------------- *)
  structure Seg =
  struct
    (* Node (sum, add, l, r): sum is up to date; add is still to be applied to
       every element below l and r. *)
    datatype tree =
        Leaf of int
      | Node of int * int * tree * tree

    (* root covers 0..n-1, or is an unused leaf when n = 0 *)
    type t = { n : int, root : tree }

    fun size ({ n, ... } : t) = n

    fun sum (Leaf v) = v
      | sum (Node (s, _, _, _)) = s

    fun applyNode (Leaf v, _, _, d) = Leaf (v + d)
      | applyNode (Node (s, a, l, r), lo, hi, d) = Node (s + d * (hi - lo + 1), a + d, l, r)

    (* children of a node over lo..hi with its pending add applied to them *)
    fun pushDown (a, l, r, lo, mid, hi) =
      if a = 0 then (l, r)
      else (applyNode (l, lo, mid, a), applyNode (r, mid + 1, hi, a))

    fun build (n, f) =
      let
        fun go (lo, hi) =
          if lo = hi then Leaf (f lo)
          else
            let
              val mid = (lo + hi) div 2
              val l = go (lo, mid)
              val r = go (mid + 1, hi)
            in Node (sum l + sum r, 0, l, r) end
      in { n = n, root = if n > 0 then go (0, n - 1) else Leaf 0 } end

    fun make n = if n < 0 then raise Subscript else build (n, fn _ => 0)

    fun fromList xs =
      let val v = Vector.fromList xs
      in build (Vector.length v, fn i => Vector.sub (v, i)) end

    fun rangeAdd (t as { n, root } : t) l r delta =
      let
        fun go (t, lo, hi) =
          if r < lo orelse hi < l then t
          else if l <= lo andalso hi <= r then applyNode (t, lo, hi, delta)
          else
            case t of
              Leaf _ => t
            | Node (_, a, lt, rt) =>
                let
                  val mid = (lo + hi) div 2
                  val (lt, rt) = pushDown (a, lt, rt, lo, mid, hi)
                  val lt = go (lt, lo, mid)
                  val rt = go (rt, mid + 1, hi)
                in Node (sum lt + sum rt, 0, lt, rt) end
      in
        if l > r then t
        else if l < 0 orelse r >= n then raise Subscript
        else { n = n, root = go (root, 0, n - 1) }
      end

    fun rangeSum ({ n, root } : t) l r =
      let
        fun go (t, lo, hi) =
          if r < lo orelse hi < l then 0
          else if l <= lo andalso hi <= r then sum t
          else
            case t of
              Leaf _ => 0
            | Node (_, a, lt, rt) =>
                let
                  val mid = (lo + hi) div 2
                  val (lt, rt) = pushDown (a, lt, rt, lo, mid, hi)
                in go (lt, lo, mid) + go (rt, mid + 1, hi) end
      in
        if l > r then 0
        else if l < 0 orelse r >= n then raise Subscript
        else go (root, 0, n - 1)
      end

    fun get t i = rangeSum t i i
    fun total ({ root, ... } : t) = sum root
    fun pointSet t i v = rangeAdd t i i (v - get t i)
    fun toList (t as { n, ... } : t) = List.tabulate (n, fn i => get t i)
  end
end
