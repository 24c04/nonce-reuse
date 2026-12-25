let h s =Z.of_string_base 16 s

let p =h"fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f"
let n =h"fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141"

let g =
  Some(h"79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798",
    h"483ada7726a3c4655da4fbfc0e1108a8fd17b448a68554199c47d08ffb10d4b8")

let md a =Z.erem a p

let add a b =
  match(a,b)with
  |None,q|q,None->q
  |Some(x1,y1),Some(x2,y2)->
    if Z.equal x1 x2&&Z.equal(md(Z.add y1 y2))Z.zero then None
    else
      let slope =
        if Z.equal x1 x2 then
          md Z.(~$3*x1*x1*invert(md(~$2*y1))p)
        else md Z.((y2-y1)*invert(md(x2-x1))p) in
      let x =md Z.((slope*slope)-x1-x2) in
      Some(x,md Z.((slope*(x1-x))-y1))

let rec mul k q =
  if Z.equal k Z.zero then None
  else
    let rest =mul(Z.shift_right k 1)(add q q) in
    if Z.is_odd k then add q rest else rest
