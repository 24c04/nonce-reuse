# nonce-reuse

Recovers a secp256k1 private key from two ECDSA signatures that used
the same nonce. I saw that ps3 signing bug and wanted to see if
the math really is *that* short and it turns out, It is...

needs dune and zarith. The signatures are hardcoded in bin/main.ml,
made with fake keys.

The curve code is just enough to check the answer. It's not constant
time.