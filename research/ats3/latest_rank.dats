#include "prelude/HATS/prelude_dats.hats"
#include "prelude/HATS/prelude_JS_dats.hats"
// Normalized fixture domain: id, timestamp rank, source rank, URL rank.
// Source and URL ranks preserve lexicographic order and equality.
datatype candidate = Candidate of (sint, sint, sint, sint)
fun before(x: candidate, y: candidate): bool =
  let
    val+ Candidate(_,tx,sx,ux) = x
    val+ Candidate(_,ty,sy,uy) = y
  in
    if tx > ty then true else if tx < ty then false else
    if sx < sy then true else if sx > sy then false else ux <= uy
  end
fun insert(x: candidate, xs: list(candidate)): list(candidate) =
  case+ xs of
  | list_nil() => list_cons_(x,list_nil_())
  | list_cons(y,ys) => if before(x,y) then list_cons_(x,xs)
                       else list_cons_(y,insert(x,ys))
fun rank(xs: list(candidate)): list(candidate) =
  case+ xs of
  | list_nil() => list_nil_()
  | list_cons(x,ys) => insert(x,rank(ys))
fun contains(xs: list(sint), x: sint): bool =
  case+ xs of
  | list_nil() => false
  | list_cons(y,ys) => if x = y then true else contains(ys,x)
fun pick(xs: list(candidate), sources: list(sint), urls: list(sint), remaining: sint): list(sint) =
  if remaining <= 0 then list_nil_() else
  case+ xs of
  | list_nil() => list_nil_()
  | list_cons(x,ys) =>
    let val+ Candidate(id,_,s,u) = x in
      if contains(sources,s) then pick(ys,sources,urls,remaining)
      else if contains(urls,u) then pick(ys,sources,urls,remaining)
      else list_cons_(id,pick(ys,list_cons_(s,sources),list_cons_(u,urls),remaining-1))
    end
fun select(xs: list(candidate), slots: sint): list(sint) =
  pick(rank(xs),list_nil_(),list_nil_(),slots)
