let h =Curve.h
let n =Curve.n

let pub_x = h"0673a3db1061bf9a152b62c447accfe8229c8e469b66277fa6a13cc14b91bd66"
let pub_y =h"9a04d3ae9cc81b7e47475308bb85f54a62c5267459eac742309a4f8e30850091"
let r =h"22d115eaede8faf240c19507010778f4a9fcf958e27e0c72b13c3c085b695645"

let z1 =h"b4f093ca4e065e9c6b17e0f0336b5892e338640faab384daed1c71866a119f2e"
let s1 =h"a3030032b9f6d3d6e437f55555783c59400d827f6a6948802f215c4f91112590"

let z2 =h"9bd6356a04e3c6242e9c4109eb6c20fe30c63468fc268125731ac8dc28728130"
let s2 =h"afb9df81fdebda5e6bc1410ebf9c892f98fb97197900b374df1b74856b5d6add"

let div a b =Z.(erem(a*invert(erem b n)n)n)

let sign z d k =
  match Curve.mul k Curve.g with
  |Some(x,_)->
    let r =Z.erem x n in
    (r,div Z.(z+r*d)k)
  |None->failwith"k is zero"

let () =
 let k =div(Z.sub z1 z2)(Z.sub s1 s2) in
  let d =div Z.((s1*k)-z1)r in
  match Curve.mul d Curve.g with
  |Some(x,y) when Z.equal x pub_x&&Z.equal y pub_y->
    Printf.printf"nonce        %s\n"(Z.format"%064x"k);
    Printf.printf"private key  %s\n"(Z.format"%064x"d);
    print_endline"matches public key";
    let same(z,s)=
      let r',s'=sign z d k in
      Z.equal r r'&&Z.equal s s' in
    Printf.printf"signing matches: %b\n"(List.for_all same[z1,s1;z2,s2])
  |_->
    print_endline"no match";exit 1
