/* eslint-disable no-unused-vars */

// We represent a [Z.t] as a javascript 32bit integers or as a BigInt.
// Like in ZArith, we guarantee that:
//  - If the number fits in a 32bit integer, it is stored in a 32bit integer,
//    not a BigInt.
//  - Conversely, if the number does not fit in a 32bit integer, it is stored in
//    a BigInt. We almost could get away with using primitive integers up to 53
//    bits, but this would require giving up marshaling (because the js_of_ocaml
//    runtime assumes that numbers are either 32bit integers or floats, and
//    refuses to marshal floats that are not exactly 32bit integers), and so we
//    don't. I am not sure this would bring much performance benefits due to the
//    additional checks required anyways (the checks for 32bit integers happen
//    in ZArith's OCaml code, so we can't replace them with checks for 53 bit
//    integers).
//
// Note that some functions in this module call other functions as utility in
// a way that doesn't respect these invariants, and so some functions can see
// non-normalized numbers as input.

//If: !wasm
//Provides: ml_z_normalize
function ml_z_normalize(x) {
  if (typeof x === "number") {
    if (x === (x | 0)) return x;
    return BigInt(x);
  }
  if (-2147483648 <= x && x <= 2147483647) return Number(x) | 0;
  return x;
}

//If: wasm
//Provides: ml_z_normalize
function ml_z_normalize(x) {
  if (typeof x === "number") {
    if (x === ((x << 1) >> 1)) return x;
    return BigInt(x);
  }
  return (x == BigInt.asIntN(31, x)) ? Number(x) : x;
}

//external mul_overflows: int -> int -> bool
//Provides: ml_z_mul_overflows
function ml_z_mul_overflows(x, y) {
  let z = x * y;
  return +(z !== (z | 0));
}

//external init: unit -> unit
//Provides: ml_z_init
//Requires: caml_zarith_marshal, caml_zarith_unmarshal, caml_custom_ops
//Requires: ml_z_hash, ml_z_compare
function ml_z_init(unit) {
  caml_custom_ops['_z'] =
  {
    serialize: caml_zarith_marshal,
    deserialize: caml_zarith_unmarshal,
    hash: ml_z_hash,
    compare: ml_z_compare,
    compare_ext: ml_z_compare,
  };
  Object.defineProperty(BigInt.prototype, 'caml_custom', { value: '_z' });
  return 0
}

//external neg: t -> t
//Provides: ml_z_neg const
//Requires: ml_z_normalize
function ml_z_neg(z1) {
  return ml_z_normalize(-z1);
}

//external add: t -> t -> t
//Provides: ml_z_add const
//Requires: ml_z_normalize
function ml_z_add(z1, z2) {
  return ml_z_normalize(BigInt(z1) + BigInt(z2));
}

//external sub: t -> t -> t
//Provides: ml_z_sub const
//Requires: ml_z_normalize
function ml_z_sub(z1, z2) {
  return ml_z_normalize(BigInt(z1) - BigInt(z2));
}

//external mul: t -> t -> t
//Provides: ml_z_mul const
//Requires: ml_z_normalize
function ml_z_mul(z1, z2) {
  return ml_z_normalize(BigInt(z1) * BigInt(z2));
}

//external div: t -> t -> t
//Provides: ml_z_div
//Requires: caml_raise_zero_divide, jsoo_z_div
function ml_z_div(z1, z2) {
  if (z2 == 0) caml_raise_zero_divide();
  return jsoo_z_div(z1, z2);
}

//external cdiv: t -> t -> t
//Provides: ml_z_cdiv
//Requires: caml_raise_zero_divide, jsoo_z_cdiv
function ml_z_cdiv(z1, z2) {
  if (z2 == 0) caml_raise_zero_divide();
  return jsoo_z_cdiv(z1, z2);
}

//external fdiv: t -> t -> t
//Provides: ml_z_fdiv
//Requires: caml_raise_zero_divide, jsoo_z_fdiv
function ml_z_fdiv(z1, z2) {
  if (z2 == 0) caml_raise_zero_divide();
  return jsoo_z_fdiv(z1, z2);
}

//external rem: t -> t -> t
//Provides: ml_z_rem
//Requires: caml_raise_zero_divide, jsoo_z_rem
function ml_z_rem(z1, z2) {
  if (z2 == 0) caml_raise_zero_divide();
  return jsoo_z_rem(z1, z2);
}

//external div_rem: t -> t -> (t * t)
//Provides: ml_z_div_rem
//Requires: ml_z_div, ml_z_rem
function ml_z_div_rem(z1, z2) {
  return [0, ml_z_div(z1, z2), ml_z_rem(z1, z2)]
}
//external succ: t -> t
//Provides: ml_z_succ const
//Requires: ml_z_normalize
function ml_z_succ(z1) {
  return ml_z_normalize(BigInt(z1) + 1n);
}

//external pred: t -> t
//Provides: ml_z_pred const
//Requires: ml_z_normalize
function ml_z_pred(z1) {
  return ml_z_normalize(BigInt(z1) - 1n);
}

//external abs: t -> t
//Provides: ml_z_abs const
//Requires: ml_z_normalize
function ml_z_abs(z1) {
  if (z1 < 0) return ml_z_normalize(-z1);
  return z1;
}

//external logand: t -> t -> t
//Provides: ml_z_logand const
//Requires: ml_z_normalize
function ml_z_logand(z1, z2) {
  return ml_z_normalize(BigInt(z1) & BigInt(z2));
}

//external logor: t -> t -> t
//Provides: ml_z_logor const
//Requires: ml_z_normalize
function ml_z_logor(z1, z2) {
  return ml_z_normalize(BigInt(z1) | BigInt(z2));
}

//external logxor: t -> t -> t
//Provides: ml_z_logxor const
//Requires: ml_z_normalize
function ml_z_logxor(z1, z2) {
  return ml_z_normalize(BigInt(z1) ^ BigInt(z2));
}

//external lognot: t -> t
//Provides: ml_z_lognot const
//Requires: ml_z_normalize
function ml_z_lognot(z1) {
  return ml_z_normalize(~z1);
}

//external shift_left: t -> int -> t
//Provides: ml_z_shift_left
//Requires: ml_z_normalize
function ml_z_shift_left(z1, amt) {
  return ml_z_normalize(BigInt(z1) << BigInt(amt));
}

//external shift_right: t -> int -> t
//Provides: ml_z_shift_right
//Requires: ml_z_normalize
function ml_z_shift_right(z1, amt) {
  return ml_z_normalize(BigInt(z1) >> BigInt(amt));
}

//external shift_right_trunc: t -> int -> t
//Provides: ml_z_shift_right_trunc
//Requires: ml_z_normalize
function ml_z_shift_right_trunc(z1, z2) {
  return ml_z_normalize(BigInt(z1) / (1n << BigInt(z2)));
}

//external of_int32: int32 -> t
//Provides: ml_z_of_int32 const
function ml_z_of_int32(i) {
  return i | 0;
}

//external of_nativeint: nativeint -> t
//Provides: ml_z_of_nativeint const
function ml_z_of_nativeint(i) {
  return i | 0;
}

//external of_int64: int64 -> t
//Provides: ml_z_of_int64 const
//Requires: caml_int64_compare, caml_int64_neg, ml_z_normalize
//Requires: caml_int64_create_lo_hi,caml_int64_hi32,caml_int64_lo32
function ml_z_of_int64(i64) {
  let neg = false;
  if (caml_int64_compare(i64, caml_int64_create_lo_hi(0, 0)) < 0) {
    neg = true;
    i64 = caml_int64_neg(i64)
  }
  let lo = caml_int64_lo32(i64) >>> 0;
  let hi = caml_int64_hi32(i64) >>> 0;
  let x = BigInt(lo) + (BigInt(hi) << 32n);
  if (neg) { x = -x }
  return ml_z_normalize(x)
}

//external of_float: float -> t
//Provides: ml_z_of_float
//Requires: caml_raise_constant, caml_named_value, jsoo_z_of_float
function ml_z_of_float(f1) {
  if (f1 == Infinity || f1 == -Infinity || f1 != f1)
    caml_raise_constant(caml_named_value("ml_z_overflow"));
  return jsoo_z_of_float(f1);
}

//external to_int: t -> int
//Provides: ml_z_to_int
//Requires: caml_raise_constant, caml_named_value
function ml_z_to_int(z1) {
  if (typeof z1 === "number" && z1 === (z1 | 0)) return z1;
  caml_raise_constant(caml_named_value("ml_z_overflow"));
}

//external to_int32: t -> int32
//Provides: ml_z_to_int32
//Requires: ml_z_to_int
function ml_z_to_int32(z1) { return ml_z_to_int(z1) }

//external to_int32_unsigned: t -> int32
//Provides: ml_z_to_int32_unsigned
//Requires: ml_z_fits_int32_unsigned, ml_z_normalize, caml_raise_constant
//Requires: caml_named_value
function ml_z_to_int32_unsigned(z1) {
  if (ml_z_fits_int32_unsigned(z1)) {
    return Number(BigInt.asIntN(32, BigInt(z1))) | 0;
  }
  caml_raise_constant(caml_named_value("ml_z_overflow"));
}

//external to_nativeint_unsigned: t -> nativeint
//Provides: ml_z_to_nativeint_unsigned
//Requires: ml_z_to_int32_unsigned
function ml_z_to_nativeint_unsigned(z1) {
  return ml_z_to_int32_unsigned(z1);
}

//external to_int64: t -> int64
//Provides: ml_z_to_int64
//Requires: ml_z_fits_int64, caml_raise_constant, caml_named_value
//Requires: caml_int64_create_lo_hi
function ml_z_to_int64(z1) {
  if (!ml_z_fits_int64(z1)) {
    caml_raise_constant(caml_named_value("ml_z_overflow"));
  }
  let z1n = BigInt(z1)
  let mask = 0xffffffffn
  let lo = Number(z1n & mask);
  let hi = Number((z1n >> 32n) & mask);
  let x = caml_int64_create_lo_hi(lo, hi);
  return x;
}

//external to_int64_unsigned: t -> int64
//Provides: ml_z_to_int64_unsigned
//Requires: ml_z_fits_int64_unsigned, caml_raise_constant, caml_named_value
//Requires: caml_int64_create_lo_hi
function ml_z_to_int64_unsigned(z1) {
  if (!ml_z_fits_int64_unsigned(z1)) {
    caml_raise_constant(caml_named_value("ml_z_overflow"));
  }
  let z1n = BigInt.asIntN(64, BigInt(z1))
  let mask = 0xffffffffn
  let lo = Number(z1n & mask);
  let hi = Number((z1n >> 32n) & mask);
  let x = caml_int64_create_lo_hi(lo, hi);
  return x;
}

//external testbit: t -> int -> bool
//Provides: ml_z_testbit const
function ml_z_testbit(z, pos) {
  return Number((BigInt(z) >> BigInt(pos)) & 1n);
}

//external to_nativeint: t -> nativeint
//Provides: ml_z_to_nativeint
//Requires: ml_z_to_int
function ml_z_to_nativeint(z1) { return ml_z_to_int(z1) }

//external format: string -> t -> string
//Provides: ml_z_format
//Requires: caml_jsbytes_of_string, caml_failwith, caml_string_of_jsbytes
//Requires: jsoo_z_format
function ml_z_format(fmt, z1) {
  fmt = caml_jsbytes_of_string(fmt);
  let res = jsoo_z_format(fmt, BigInt(z1));
  if (res === -1) caml_failwith("Unsupported format '" + fmt + "'");
  return caml_string_of_jsbytes(res);
}

//external of_substring_base: int -> string -> pos:int -> len:int -> t
//Provides: ml_z_of_substring_base
//Requires: jsoo_z_of_js_string_base, caml_jsbytes_of_string
//Requires: caml_invalid_argument
function ml_z_of_substring_base(base, s, pos, len) {
  s = caml_jsbytes_of_string(s);
  if (pos != 0 || len != s.length) {
    if (s.length - pos < len) {
      caml_invalid_argument("Z.of_substring_base: invalid offset or length");
    }
    s = s.slice(pos, pos + len);
  }
  let res = jsoo_z_of_js_string_base(base, s);
  if (res === null) caml_invalid_argument("Z.of_substring_base: invalid digit");
  return res;
}

//external compare: t -> t -> int
//Provides: ml_z_compare const
function ml_z_compare(z1, z2) {
  return z1 == z2 ? 0 : z1 > z2 ? 1 : -1;
}

//external equal: t -> t -> bool
//Provides: ml_z_equal const
function ml_z_equal(z1, z2) {
  return z1 == z2 ? 1 : 0;
}

//external sign: t -> int
//Provides: ml_z_sign const
function ml_z_sign(z1) {
  return z1 == 0 ? 0 : z1 > 0 ? 1 : -1;
}

//external gcd: t -> t -> t
//Provides: ml_z_gcd
//Requires: ml_z_normalize
function ml_z_gcd(z1, z2) {
  let a = BigInt(z1);
  if (a < 0) a = -a;
  let b = BigInt(z2);
  if (b < 0) b = -b;
  if (a === b) return ml_z_normalize(a);
  if (a === 0n) return ml_z_normalize(b);
  if (b === 0n) return ml_z_normalize(a);
  let c = 1n, d, t;
  function min(a, b) { return a < b ? a : b }
  while ((a & 1n) === 0n && (b & 1n) === 0n) {
    d = min(a & -a, b & -b);
    a /= d;
    b /= d;
    c *= d;
  }
  while ((a & 1n) === 0n) {
    a /= a & -a;
  }
  do {
    while ((b & 1n) === 0n) {
      b /= b & -b;
    }
    if (a > b) {
      t = b; b = a; a = t;
    }
    b -= a;
  } while (b !== 0n);
  return ml_z_normalize(c === 1n ? a : a * c);
}

// The functions below that look at every bit or every 32-bit word of a
// nonnegative BigInt read it once through [toString(16)] (linear for a
// power-of-two radix) rather than shifting it a bit or a word at a time, which
// allocates a new BigInt per step and is quadratic in the size of [z].

//Provides: jsoo_z_numbits_abs const
function jsoo_z_numbits_abs(z) {
  // [z] a nonnegative BigInt: the n with 2^{n-1} <= z < 2^n (0 for 0)
  if (z === 0n) return 0;
  let s = z.toString(16);
  return 4 * (s.length - 1) + (32 - Math.clz32(parseInt(s[0], 16)));
}

//Provides: jsoo_z_words32_abs const
function jsoo_z_words32_abs(z) {
  // [z] a nonnegative BigInt: its 32-bit words, least significant first, as
  // unsigned numbers ([0] for 0)
  let s = z.toString(16);
  let words = [];
  for (let e = s.length; e > 0; e -= 8)
    words.push(parseInt(s.slice(Math.max(0, e - 8), e), 16));
  return words;
}

//external numbits: t -> int
//Provides: ml_z_numbits const
//Requires: jsoo_z_numbits_abs
function ml_z_numbits(z1) {
  if (z1 < 0) z1 = -z1;
  return jsoo_z_numbits_abs(BigInt(z1)); // 2^{n-1} <= |x| < 2^n
}

//external fits_int: t -> bool
//Provides: ml_z_fits_int const
function ml_z_fits_int(z1) {
  return typeof z1 === "number" ? +(z1 === (z1 | 0)) : 0;
}

//external fits_int32: t -> bool
//Provides: ml_z_fits_int32
//Requires: ml_z_fits_int
function ml_z_fits_int32(z1) {
  return ml_z_fits_int(z1);
}

//external fits_int32_unsigned: t -> bool
//Provides: ml_z_fits_int32_unsigned
function ml_z_fits_int32_unsigned(z1) {
  return +(0 <= z1 && z1 <= 4294967295);
}

//external fits_int64_unsigned: t -> bool
//Provides: ml_z_fits_int64_unsigned
function ml_z_fits_int64_unsigned(z1) {
  return +(0 <= z1 && z1 <= 18446744073709551615n);
}

//external fits_nativeint_unsigned: t -> bool
//Provides: ml_z_fits_nativeint_unsigned
//Requires: ml_z_fits_int32_unsigned
function ml_z_fits_nativeint_unsigned(z1) {
  return ml_z_fits_int32_unsigned(z1);
}


//external fits_int64: t -> bool
//Provides: ml_z_fits_int64
function ml_z_fits_int64(z1) {
  if (z1 <= 9223372036854775807n && z1 >= -9223372036854775808n)
    return 1
  else
    return 0
}

//external fits_nativeint: t -> bool
//Provides: ml_z_fits_nativeint
//Requires: ml_z_fits_int
function ml_z_fits_nativeint(z1) {
  return ml_z_fits_int(z1);
}

//external powm: t -> t -> t -> t
//Provides: ml_z_powm
//Requires: caml_raise_zero_divide, jsoo_z_powm
function ml_z_powm(z1, z2, z3) {
  if (z3 == 0) caml_raise_zero_divide();
  if (z3 == 1 || z3 == -1) return 0;
  if (z2 == 0) return 1;
  return jsoo_z_powm(z1, z2, z3);
}

//external pown: t -> t -> t
//Provides: ml_z_pow
//Requires: caml_failwith, ml_z_normalize, caml_invalid_argument
function ml_z_pow(z1, i1) {
  if (i1 < 0) {
    caml_invalid_argument("Z.pow: exponent must be nonnegative");
  }
  return ml_z_normalize(BigInt(z1) ** BigInt(i1));
}

//external hash: t -> int
//Provides: ml_z_hash const
//Requires: caml_hash_mix_int, jsoo_z_words32_abs
function ml_z_hash(z1) {
  let z1n = BigInt(z1);
  let neg = z1n < 0;
  if (neg) z1n = -z1n;

  let acc = 0;
  let words = jsoo_z_words32_abs(z1n);
  let len = words.length;
  for (let i = 0; i < len - 1; i++) {
    acc = caml_hash_mix_int(acc, words[i]);
  }
  acc = caml_hash_mix_int(acc, words[len - 1] | 0);
  if (len % 2 !== 0) {
    acc = caml_hash_mix_int(acc, 0);
  }
  if (neg) {
    acc = acc + 1
  }
  return acc | 0
}

//external to_bits: t -> string
//Provides: ml_z_to_bits const
//Requires: caml_string_of_jsbytes, jsoo_z_to_bits
function ml_z_to_bits(z1) {
  return caml_string_of_jsbytes(jsoo_z_to_bits(BigInt(z1)));
}

//external of_bits: string -> t
//Provides: ml_z_of_bits const
//Requires: caml_jsbytes_of_string, jsoo_z_of_bits
function ml_z_of_bits(z1) {
  return jsoo_z_of_bits(caml_jsbytes_of_string(z1));
}

//external powm_sec: t -> t -> t -> t
//Provides: ml_z_powm_sec
//Requires: caml_failwith, ml_z_powm, caml_invalid_argument
function ml_z_powm_sec(z1, z2, z3) {
  if (z1 < 0) z3 = -z3;
  // powm_sec requires that the exponent be positive
  if (z2 < 1) {
    caml_invalid_argument("Z.powm_sec: exponent must be positive");
  }
  if ((BigInt(z3) & 1n) !== 1n) {
    caml_invalid_argument("Z.powm_sec: modulus must be odd");
  }
  return ml_z_powm(z1, z2, z3)
}

//external root: t -> int -> t
//Provides: ml_z_root
//Requires: ml_z_normalize, ml_z_numbits, caml_invalid_argument
function ml_z_root(z, i) {
  if ((typeof i === "bigint" ? i % 2n === 0n : i % 2 === 0) && z < 0) {
    caml_invalid_argument("Z.root: even root of a negative number");
  }

  if (z == 0 || z == 1) {
    return Number(z) | 0;
  }
  z = BigInt(z);
  i = BigInt(i);
  var log2z = ml_z_numbits(z);
  var i_minus_1 = i - 1n;
  // Start with an upper bound of the root
  var x = 1n << ((BigInt(log2z) + i_minus_1) / i);
  while (1) {
    // Use Newton's method to get a better approximation of the root
    var next = ((i_minus_1 * x) + (z / (x ** i_minus_1))) / i;
    // The sequence is strictly decreasing until we reach the result
    // See https://github.com/waldemarhorwat/integer-roots for a proof
    if (x <= next) {
      return ml_z_normalize(x);
    }
    x = next
  }
}

//external rootrem: t -> int -> t * t
//Provides: ml_z_rootrem
//Requires: ml_z_root, ml_z_normalize, caml_invalid_argument
function ml_z_rootrem(z, i) {
  if (i % 2 === 0 && z < 0) {
    caml_invalid_argument("Z.rootrem: even root of a negative number");
  }

  let ans = ml_z_root(z, i);

  return [0, ans, ml_z_normalize(BigInt(z) - (BigInt(ans) ** BigInt(i)))];
}

//external invert: t -> t -> t
//Provides: ml_z_invert
//Requires: caml_raise_zero_divide, jsoo_z_invert
function ml_z_invert(a, n) {
  if (n == 1 || n == -1) return 0;
  if (n == 0 && (a == 1 || a == -1)) return a;
  if (n == 0 || a == 0) caml_raise_zero_divide();
  let r = jsoo_z_invert(a, n);
  if (r === null) caml_raise_zero_divide();
  return r;
}

//external perfect_power: t -> bool
//Provides: ml_z_perfect_power
//Requires: caml_failwith, ml_z_numbits, ml_z_root, ml_z_pow
function ml_z_perfect_power(z) {
  // Return true if op is a perfect power, i.e., if there exist integers a and
  // b, with b > 1, such that op = a^b.
  // Otherwise false.
  if (z == 0 || z == 1 || z == -1) return 1;

  let zp = z < 0 ? -z : z;
  let log2z = ml_z_numbits(zp);
  for (let b = 2; b <= log2z; b++) {
    if (z < 0 && b % 2 == 0) continue;
    let p = ml_z_root(zp, b);
    if (z < 0) p = -p;
    let r = ml_z_pow(p, b);
    if (z == r) {
      return 1;
    }
  }
  return 0;
}

//external perfect_square: t -> bool
//Provides: ml_z_perfect_square
//Requires: ml_z_root
function ml_z_perfect_square(z) {
  if (z < 0) return 0;
  let root = BigInt(ml_z_root(z, 2));
  if (root * root == z) {
    return 1;
  } else {
    return 0
  }
}

//Must have 0 <= low <= high
//Provides: jsoo_bigint_rand_between
function jsoo_bigint_rand_between(low, high) {
  let range = high - low + 1n;
  let base = 1e7, bigbase = BigInt(base);
  let result = 0n, restricted = true;

  let digits = [];
  while (range >= bigbase) {
    digits.push(Number(range % bigbase));
    range /= bigbase;
  }
  digits.push(Number(range));
  digits.reverse();

  for (let i = 0; i < digits.length; i++) {
    let top = restricted ? digits[i] | 0 : base;
    range /= bigbase;
    let digit = Math.floor(Math.random() * top);
    result *= bigbase;
    result += BigInt(digit);
    if (digit < top) restricted = false;
  }
  return low + result;
}

//Provides: jsoo_bigint_mod_pow
function jsoo_bigint_mod_pow(self, exp, mod) {
  if (mod === 0n) throw new Error("Cannot take modPow with modulo 0");
  if (exp < 0) throw new Error("Cannot take modPow with negative exponent");
  let r = 1n, base = self % mod;
  while (exp > 0) {
    if (base === 0n) return 0n;
    if ((exp & 1n) === 1n) r = (r * base) % mod;
    exp >>= 1n;
    base = (base * base) % mod;
  }
  return r;
}

//external probab_prime: t -> int -> int
//Provides: ml_z_probab_prime const
//Requires: jsoo_bigint_mod_pow, jsoo_bigint_rand_between
//Note: called with [1n] from [ml_z_primorial]
function ml_z_probab_prime(z, i) {
  if (z < 0) z = -z;

  // Test for basic primes (multiples of 2, 3, 5)
  if (z == 1) return 0;
  if (z == 2 || z == 3 || z == 5) return 1;
  let n = BigInt(z);
  if (n % 2n === 0n || n % 3n === 0n || n % 5n === 0n) return 0;
  if (z < 49) return 1;

  // Miller-Rabin test
  let nPrev = n - 1n,
    b = nPrev,
    r = 0,
    a, d, j, x;
  while (b % 2n === 0n) b /= 2n, r++;
  next: for (j = 0; j < i; j++) {
    a = jsoo_bigint_rand_between(2n, n - 2n);
    x = jsoo_bigint_mod_pow(a, b, n);
    if (x === 1n || x === nPrev) continue;
    for (d = r - 1; d != 0; d--) {
      x = (x * x) % n;
      if (x === 1n) return 0;
      if (x === nPrev) continue next;
    }
    return 0;
  }
  return 1;
}

//external nextprime: t -> t
//Provides: ml_z_nextprime const
//Requires: ml_z_normalize, ml_z_probab_prime
function ml_z_nextprime(z1) {
  // Interestingly, the zarith next_prime only returns
  // probabalistic primes.  We do the same, with the
  // same probablistic parameter of 25.
  // https://fossies.org/dox/gmp-6.1.2/mpz_2nextprime_8c_source.html

  if (z1 < 1 || z1 == 1) {
    return 2;
  }

  let z1n = BigInt(z1)
  if ((z1n & 1n) === 1n) {
    z1n += 2n;
  } else {
    z1n += 1n;
  }

  for (; ;) {
    if (ml_z_probab_prime(z1n, 25)) {
      return ml_z_normalize(z1n);
    } else {
      z1n += 2n;
    }
  }
}

//external c_extract: t -> int -> int -> t
//Provides: ml_z_extract
//Requires: caml_failwith, ml_z_normalize
function ml_z_extract(z1, pos, len) {
  return ml_z_normalize((BigInt(z1) >> BigInt(pos)) & ((1n << BigInt(len)) - 1n));
}

//external c_extract_small: t -> int -> int -> t
//Provides: ml_z_extract_small
function ml_z_extract_small(z1, pos, len) {
  return Number(BigInt.asIntN(32, z1 >> BigInt(pos))) & ((1 << len) - 1);
}

//external gcdext_intern: t -> t -> (t * t * bool)
//Provides: ml_z_gcdext_intern
//Requires: caml_raise_zero_divide, jsoo_z_gcdext_intern
function ml_z_gcdext_intern(z1, z2) {
  if (z1 == 0) caml_raise_zero_divide();
  let res = jsoo_z_gcdext_intern(z1, z2);
  return [0, res[0], res[1], 1];
}

//external sqrt: t -> t
//Provides: ml_z_sqrt
//Requires: ml_z_root, caml_invalid_argument
function ml_z_sqrt(z1) {
  if (z1 < 0) {
    caml_invalid_argument("Z.sqrt: square root of a negative number");
  }
  return ml_z_root(z1, 2);
}

//external sqrt_rem: t -> (t * t)
//Provides: ml_z_sqrt_rem
//Requires: ml_z_root, caml_invalid_argument, ml_z_normalize
function ml_z_sqrt_rem(z) {
  if (z < 0) {
    caml_invalid_argument("Z.sqrt_rem: square root of a negative number");
  }
  let root = ml_z_root(z, 2);
  let rootn = BigInt(root);
  let diff = BigInt(z) - rootn * rootn;
  return [0, root, ml_z_normalize(diff)]
}

//external trailing_zeros: t -> int
//Provides: ml_z_trailing_zeros const
//Requires: jsoo_z_numbits_abs
function ml_z_trailing_zeros(z) {
  if (z == 0) {
    // max_int in 32bit
    return 0x7fffffff;
  }
  if (z < 0) z = -z;
  let zn = BigInt(z);
  // the lowest set bit of zn, alone
  return jsoo_z_numbits_abs(zn & -zn) - 1;
}

//external popcount: t -> int
//Provides: ml_z_popcount
//Requires: caml_raise_constant, caml_named_value, jsoo_z_popcount
function ml_z_popcount(z) {
  if (z < 0) caml_raise_constant(caml_named_value("ml_z_overflow"));
  let i = jsoo_z_popcount(BigInt(z));
  if (i !== (i | 0)) caml_raise_constant(caml_named_value("ml_z_overflow"));
  return i | 0;
}

//external hamdist: t -> t -> int
//Provides: ml_z_hamdist
//Requires: jsoo_z_hamdist, caml_raise_constant, caml_named_value
function ml_z_hamdist(z1, z2) {
  if ((z1 < 0) !== (z2 < 0))
    caml_raise_constant(caml_named_value("ml_z_overflow"));
  return jsoo_z_hamdist(z1, z2);
}

//external size: t -> int
//Provides: ml_z_size const
//Requires: jsoo_z_numbits_abs
function ml_z_size(z1) {
  // Claim to be a 32-bit architecture.
  if (z1 < 0) z1 = -z1;
  let len = Math.ceil(jsoo_z_numbits_abs(BigInt(z1)) / 32);
  return Math.max(len, 1) | 0;
}

//external divexact: t -> t -> t
//Provides: ml_z_divexact
//Requires: ml_z_div
function ml_z_divexact(z1, z2) {
  return ml_z_div(z1, z2);
}


//Provides: caml_zarith_marshal
function caml_zarith_marshal(writer, v, sz) {
  let vn = BigInt(v);
  let neg = vn < 0;
  if (neg) vn = -vn;
  let bits = [];
  while (vn >= 2 ** 32) {
    bits.push(Number(vn & 0xffffffffn));
    vn >>= 32n;
  }
  bits.push(Number(vn) | 0);
  writer.write(8, neg ? 1 : 0);
  let block = bits.length;
  let len = block * 4;
  writer.write(32, len);
  for (let i = 0; i < block; i++) {
    writer.write(8, (bits[i] >>> 0) & 0xff);
    writer.write(8, (bits[i] >>> 8) & 0xff);
    writer.write(8, (bits[i] >>> 16) & 0xff);
    writer.write(8, (bits[i] >>> 24) & 0xff);
  }
  sz[0] = 4 * (1 + (((len + 3) / 4) | 0));
  sz[1] = 8 * (1 + (((len + 7) / 8) | 0));
}

//Provides: caml_zarith_unmarshal
//Requires: caml_failwith, ml_z_normalize
function caml_zarith_unmarshal(reader, sz) {
  let negate;
  switch (reader.read8u()) {
    case 1: negate = true; break;
    case 0: negate = false; break;
    default: caml_failwith("input_value: z (malformed input)");
  }
  let len = reader.read32u();
  let x = 0n;
  for (let i = 0; i < len / 4; i++) {
    let y = reader.read8u();
    y |= reader.read8u() << 8
    y |= reader.read8u() << 16
    y |= reader.read8u() << 24
    x |= BigInt.asUintN(32, BigInt(y)) << (BigInt(i) * 32n);
  }
  if (negate) x = -x;
  sz[0] = len + 4;
  return ml_z_normalize(x)
}

//Provides: ml_z_divisible
function ml_z_divisible(a, b) {
  if (a == 0 && b == 0) return 1;
  if (b == 0) return 0;
  if (b == 1) return 1;
  if (b == 2 || b == -2) return +((BigInt(a) & 1n) === 0n);
  return +((BigInt(a) % BigInt(b)) === 0n);
}

//Provides: ml_z_congruent
//Requires: ml_z_divisible
function ml_z_congruent(a, b, c) {
  return ml_z_divisible(BigInt(a) - BigInt(b), c);
}

//external remove : t -> t -> t * int
//Provides: ml_z_remove
//Requires: caml_raise_zero_divide, jsoo_z_remove
function ml_z_remove(a, b) {
  if (b == 0) caml_raise_zero_divide();
  if (a == 0 || b == 1 || b == -1) return [0, a, 0];
  let res = jsoo_z_remove(a, b);
  return [0, res[0], res[1]];
}

//external fac : int -> t
//Provides: ml_z_fac
//Requires: ml_z_facM, caml_invalid_argument
function ml_z_fac(i) {
  if (i < 0) caml_invalid_argument("Z.fac: non-positive argument");
  return ml_z_facM(i, 1);
}

//external fac2 : int -> t
//Provides: ml_z_fac2
//Requires: ml_z_facM, caml_invalid_argument
function ml_z_fac2(i) {
  if (i < 0) caml_invalid_argument("Z.fac2: non-positive argument");
  return ml_z_facM(i, 2);
}

//external facM : int -> int -> t
//Provides: ml_z_facM
//Requires: caml_invalid_argument, ml_z_normalize
function ml_z_facM(i, m) {
  if (i < 0 || m < 0) caml_invalid_argument("Z.facM: non-positive argument");
  if (m == 0) return i;
  let mn = BigInt(m);
  let current = BigInt(i);
  let res = 1n;
  while (current > 0) {
    res *= current;
    current -= mn;
  }
  return ml_z_normalize(res);
}

//external fib : int -> t
//Provides: ml_z_fib
//Requires: caml_invalid_argument, ml_z_normalize
function ml_z_fib(i) {
  if (i < 0) caml_invalid_argument("Z.fib: negative arguments");
  if (i == 0 || i == 1) return i;
  let a = 0n, b = 1n;
  for (let k = 1; k < i; k++) {
    let b2 = b;
    b += a;
    a = b2;
  }
  return ml_z_normalize(b);
}

//external lucnum : int -> t
//Provides: ml_z_lucnum
//Requires: caml_invalid_argument, ml_z_normalize
function ml_z_lucnum(i) {
  if (i < 0) caml_invalid_argument("Z.lucnum: negative arguments");
  if (i == 0) return 2;
  if (i == 1) return 1;
  let a = 2n, b = 1n;
  for (let k = 1; k < i; k++) {
    let b2 = b;
    b += a;
    a = b2;
  }
  return ml_z_normalize(b);
}

//Provides: ml_z_jacobi
//Requires: caml_invalid_argument, jsoo_z_jacobi
function ml_z_jacobi(n, k) {
  let kn = BigInt(k);
  if (kn <= 0n || kn % 2n !== 1n)
    caml_invalid_argument("Z.jacobi: second argument is negative or even");
  return jsoo_z_jacobi(n, k);
}

//Provides: ml_z_legendre
//Requires: ml_z_jacobi
function ml_z_legendre(a, b) {
  return ml_z_jacobi(a, b);
}

//Provides: ml_z_kronecker
//Requires: jsoo_z_kronecker
function ml_z_kronecker(n, k) {
  return jsoo_z_kronecker(n, k);
}

//Provides: ml_z_primorial
//Requires: ml_z_probab_prime, ml_z_normalize, caml_invalid_argument
function ml_z_primorial(a) {
  if (a < 0) caml_invalid_argument("Z.primorial: non-positive argument");
  let z1 = 1n;
  let res = 1n;
  while (z1 <= a) {
    if (ml_z_probab_prime(z1, 25)) {
      res *= z1;
    }
    if (z1 === 1n || z1 === 2n) z1 += 1n;
    else z1 += 2n;
  }
  return ml_z_normalize(res);
}

//Provides: ml_z_bin
//Requires: caml_invalid_argument, jsoo_z_bin
function ml_z_bin(n, k) {
  if (k < 0) caml_invalid_argument("Z.bin: non-positive argument");
  return jsoo_z_bin(n, k);
}

//Provides: jsoo_z_div const
//Requires: ml_z_normalize
function jsoo_z_div(z1, z2) {
  return ml_z_normalize(BigInt(z1) / BigInt(z2))
}

//Provides: jsoo_z_rem const
//Requires: ml_z_normalize
function jsoo_z_rem(z1, z2) {
  return ml_z_normalize(BigInt(z1) % BigInt(z2))
}

//Provides: jsoo_z_cdiv
//Requires: jsoo_z_div, ml_z_add
function jsoo_z_cdiv(z1, z2) {
  if (z1 == 0) return 0;
  if ((z1 > 0) == (z2 > 0)) /* Multiplication is like a signwise xor */ {
    if (BigInt(z1) % BigInt(z2) != 0) {
      return ml_z_add(jsoo_z_div(z1, z2), 1n);
    }
  }
  return jsoo_z_div(z1, z2);
}

//Provides: jsoo_z_fdiv
//Requires: jsoo_z_div, ml_z_sub
function jsoo_z_fdiv(z1, z2) {
  if (z1 == 0) return 0;
  if ((z1 > 0) != (z2 > 0)) /* Multiplication is like a signwise xor */ {
    if (BigInt(z1) % BigInt(z2) != 0) {
      return ml_z_sub(jsoo_z_div(z1, z2), 1n);
    }
  }
  return jsoo_z_div(z1, z2);
}

//Provides: jsoo_z_of_float const
//Requires: ml_z_normalize
function jsoo_z_of_float(f1) {
  return ml_z_normalize(BigInt(f1 < 0 ? Math.ceil(f1) : Math.floor(f1)));
}

//If: wasm
//Provides: wasm_z_of_int32 const
function wasm_z_of_int32(z) {
  // z does not fit in an integer
  return BigInt(z);
}

//If: wasm
//Provides: wasm_z_to_int32 const
function wasm_z_to_int32(z) {
  return Number(z)
}

//If: wasm
//Provides: wasm_z_to_int64 const
function wasm_z_to_int64(z) {
  return z;
}

//If: wasm
//Provides: wasm_z_fits_int32 const
function wasm_z_fits_int32(z) {
  return +(z == BigInt.asIntN(32, z));
}

//If: wasm
//Provides: wasm_z_fits_int32_unsigned const
function wasm_z_fits_int32_unsigned(z) {
  return +(z == BigInt.asUintN(32, z));
}

//If: wasm
//Provides: wasm_z_fits_int64 const
function wasm_z_fits_int64(z) {
  return +(z == BigInt.asIntN(64, z));
}

//If: wasm
//Provides: wasm_z_fits_int64_unsigned const
function wasm_z_fits_int64_unsigned(z) {
  return +(z == BigInt.asUintN(64, z));
}

//Provides: jsoo_z_format
function jsoo_z_format(fmt, z1) {
  z1 = BigInt(z1);
  var base = 10;
  var cas = 0;
  var width = 0;
  var alt = 0;
  var dir = 0;
  var sign = '';
  var pad = ' ';
  var idx = 0;
  var prefix = "";
  while (fmt[idx] == '%') idx++;
  for (; ; idx++) {
    if (fmt[idx] == '#') alt = 1;
    else if (fmt[idx] == '0') pad = '0';
    else if (fmt[idx] == '-') dir = 1;
    else if (fmt[idx] == ' ' || fmt[idx] == '+') sign = fmt[idx];
    else break;
  }
  if (z1 < 0) { sign = '-'; z1 = -z1 };
  for (; fmt[idx] >= '0' && fmt[idx] <= '9'; idx++)
    width = 10 * width + (+fmt[idx]);
  switch (fmt[idx]) {
    case 'i': case 'd': case 'u': break;
    case 'b': base = 2; if (alt) prefix = "0b"; break;
    case 'o': base = 8; if (alt) prefix = "0o"; break;
    case 'x': base = 16; if (alt) prefix = "0x"; break;
    case 'X': base = 16; if (alt) prefix = "0X"; cas = 1; break;
    default:
      return -1;
  }
  if (dir) pad = ' ';
  var res = z1.toString(base);
  if (cas === 1) {
    res = res.toUpperCase();
  }
  var size = res.length;
  if (pad == ' ') {
    if (dir) {
      res = sign + prefix + res;
      for (; res.length < width;) res = res + pad;
    } else {
      res = sign + prefix + res;
      for (; res.length < width;) res = pad + res;
    }
  } else {
    var pre = sign + prefix;
    for (; res.length + pre.length < width;) res = pad + res;
    res = pre + res;
  }
  return res;
}

//Provides: jsoo_z_of_js_string_base
//Requires: ml_z_normalize
function jsoo_z_of_js_string_base(base, s) {
  if (base == 0) {
    base = 10;
    var p = 0;
    var sign = 1;
    if (s[p] == '-') { sign = -1; p++ }
    else if (s[p] == '+') { p++ }
    if (s[p] == '0') {
      p++;
      if (s.length == p) {
        return 0;
      } else {
        var bc = s[p];
        if (bc == 'o' || bc == 'O') {
          base = 8;
        } else if (bc == 'x' || bc == 'X') {
          base = 16;
        } else if (bc == 'b' || bc == 'B') {
          base = 2;
        }
        if (base != 10) {
          s = s.substring(p + 1);
          if (sign == -1) s = "-" + s;
        }
      }
    }
  }
  function digit(code) {
    if (code >= 48 && code <= 57) return code - 48;
    if (code >= 97 && code <= 102) return code - 97 + 10;
    if (code >= 65 && code <= 70) return code - 65 + 10;
    return 1000;
  }
  var negative = false;
  var i = 0;
  if (s[i] == '+') {
    s = s.substring(1);
  }
  else if (s[i] == '-') {
    negative = true;
    i++;
  }
  if (s[i] == '_') return null;
  s = s.replace(/_/g, '');
  if (s == '-' || s == '') s = '0';
  var res = 0n;
  var base2 = BigInt(base);
  for (; i < s.length; i++) {
    var c = digit(s.charCodeAt(i));
    if (c >= base) return null;
    res = res * base2 + BigInt(c)
  }
  if (negative) res = -res;
  return ml_z_normalize(res);
}

//If: wasm
//Provides: wasm_z_hash const
//Requires: jsoo_z_words32_abs
function wasm_z_hash(caml_hash_mix_int, z1) {
  z1 = BigInt(z1);
  var neg = z1 < 0;
  if (neg) z1 = - z1;
  var words = z1 === 0n ? [] : jsoo_z_words32_abs(z1);
  var i = words.length;
  var acc = 0;
  for (var k = 0; k < i; k++) {
    acc = caml_hash_mix_int(acc, words[k] | 0);
  }
  if (i & 1) acc = caml_hash_mix_int(acc, 0);
  if (neg) acc++;
  return acc;
}

//Provides: jsoo_z_to_bits const
function jsoo_z_to_bits(z1, pad) {
  // [Z.to_bits] pads its output to a whole number of limbs. Limbs are 4 bytes
  // here (like 32-bit native); wasm in portable-int mode passes 8 to mirror
  // 64-bit native exactly.
  pad = pad || 4;
  z1 = BigInt(z1);
  if (z1 < 0) z1 = -z1;
  var res = "";
  while (z1 != 0) {
    res += String.fromCharCode(Number(z1 & 255n));
    z1 >>= 8n;
  }
  while (res.length % pad != 0) {
    res += String.fromCharCode(0);
  }
  return res;
}

//Provides: jsoo_z_of_bits const
//Requires: ml_z_normalize
function jsoo_z_of_bits(s) {
  var r = 0n;
  for (var i = s.length - 1; i >= 0; i--) {
    var d = s.charCodeAt(i);
    r = (r << 8n) + BigInt(d);
  }
  return ml_z_normalize(r);
}

//Provides: jsoo_z_gcdext_intern
//Requires: ml_z_normalize
function jsoo_z_gcdext_intern(z1, z2) {
  z1 = BigInt(z1);
  z2 = BigInt(z2);
  var a = z1;
  var b = z2;
  var x = 0n;
  var lastx = 1n;
  var y = 1n;
  var lasty = 1n;
  var q, t, r;
  while (b != 0n) {
    q = a / b;
    r = a - (q * b);
    t = x;
    x = lastx - (q * x);
    lastx = t;
    t = y;
    y = lasty - (q * y);
    lasty = t;
    a = b;
    b = r;
  }
  if (a < 0)
    return [ml_z_normalize(-a), ml_z_normalize(-lastx)]
  else
    return [ml_z_normalize(a), ml_z_normalize(lastx)]
}

//Provides: jsoo_z_invert
//Requires: jsoo_z_gcdext_intern, ml_z_normalize
function jsoo_z_invert(a, n) {
  a = BigInt(a);
  n = BigInt(n);
  var n_abs = (n < 0) ? (-n) : n;
  var x = jsoo_z_gcdext_intern(a, n);
  var r = BigInt(x[1]);
  var tmp = (a * r) % n;
  if (tmp < 0) tmp += n_abs;
  if (r < 0) r += n_abs;
  if (tmp == 1) {
    return ml_z_normalize(r);
  }
  return null;
}

//Provides: jsoo_z_popcount
function jsoo_z_popcount(z) {
  if (z < 0) return -1;
  // the set bits of each hexadecimal digit
  var s = BigInt(z).toString(16);
  var i = 0;
  for (var k = 0; k < s.length; k++) {
    var d = parseInt(s[k], 16);
    i += (d & 1) + ((d >> 1) & 1) + ((d >> 2) & 1) + (d >> 3);
  }
  return i;
}

//Provides: jsoo_z_hamdist
//Requires: jsoo_z_popcount
function jsoo_z_hamdist(z1, z2) {
  return jsoo_z_popcount(BigInt(z1) ^ BigInt(z2));
}

//Provides: jsoo_z_remove
//Requires: ml_z_normalize
function jsoo_z_remove(a, b) {
  a = BigInt(a);
  b = BigInt(b);
  var i = 0;
  while (a % b == 0) {
    a = a / b;
    i++;
  }
  return [ml_z_normalize(a), i];
}

//Provides: jsoo_z_powm
//Requires: ml_z_normalize, ml_z_invert, jsoo_bigint_mod_pow
function jsoo_z_powm(z1, z2, z3) {
  let z3n = BigInt(z3);
  if (z2 < 0) {
    let inv = BigInt(ml_z_invert(z1, z3));
    let r = jsoo_bigint_mod_pow(inv, BigInt(-z2), z3n);
    if (r < 0) r = r + (z3n < 0 ? -z3n : z3n);
    return ml_z_normalize(r);
  } else {
    let r = jsoo_bigint_mod_pow(BigInt(z1), BigInt(z2), z3n);
    if (r < 0) r = r + (z3n < 0 ? -z3n : z3n);
    return ml_z_normalize(r);
  }
}

//Provides: jsoo_z_jacobi
function jsoo_z_jacobi(n, k) {
  n = BigInt(n);
  k = BigInt(k);
  n = n % k;
  if (n < 0) n += k;
  var t = 1;
  while (n) {
    while ((n & 1n) == 0) {
      n >>= 1n;
      var r = k & 7n;
      if (r == 3 || r == 5) {
        t = -t
      }
    }
    var n1 = n, k1 = k;
    n = k1;
    k = n1;
    if (((n & 3n) == 3) && ((k & 3n) == 3)) {
      t = -t
    }
    n = n % k;
  }
  if (k == 1)
    return t
  else
    return 0
}

//Provides: jsoo_z_kronecker
//Requires: jsoo_z_jacobi
function jsoo_z_kronecker(n, k) {
  n = BigInt(n);
  k = BigInt(k);
  // (n/0) is 1 for n = +-1 and 0 otherwise.
  if (k == 0n) return n == 1n || n == -1n ? 1 : 0;
  var t = 1;
  // (n/-1) is -1 for negative n and 1 otherwise.
  if (k < 0n) {
    k = -k;
    if (n < 0n) t = -t;
  }
  // (n/2) is 0 for even n, 1 for n = +-1 mod 8 and -1 for n = +-3 mod 8.
  while ((k & 1n) == 0n) {
    k >>= 1n;
    if ((n & 1n) == 0n) return 0;
    var r = n & 7n;
    if (r == 3n || r == 5n) t = -t;
  }
  // What is left is the Jacobi symbol, for an odd positive k.
  return t * jsoo_z_jacobi(n, k);
}

//Provides: jsoo_z_bin
//Requires: ml_z_normalize, ml_z_neg
function jsoo_z_bin(n, k) {
  var n = BigInt(n);
  var k = BigInt(k);
  var coeff;
  if (n < 0) {
    coeff = jsoo_z_bin(-n + k - 1n, k);
    if (k & 1n) coeff = ml_z_neg(coeff);
    return coeff;
  }
  if (k > n) return 0;
  var k2 = n - k;
  if (k2 < k) k = k2;
  var coeff = 1n;
  for (var i = 1n; i <= k; i++)
    coeff = coeff * (n - i + 1n) / i;
  return ml_z_normalize(coeff);
}

//If: wasm
//Provides: wasm_z_serialize
function wasm_z_serialize(caml_serialize_int_1, s, z, nb) {
  // [nb] is the byte count announced in the marshalled data; it can exceed the
  // minimal number of 32-bit words (in portable-int mode, whole 64-bit limbs
  // are serialized, as on 64-bit native), in which case we pad with zeros.
  if (z < 0) z = -z;
  for (var i = 0; i < nb / 4; i++) {
    var x = Number(BigInt.asIntN(32, z));
    caml_serialize_int_1(s, x);
    caml_serialize_int_1(s, x >>> 8);
    caml_serialize_int_1(s, x >>> 16);
    caml_serialize_int_1(s, x >>> 24);
    z >>= 32n;
  }
}

//If: wasm
//Provides: wasm_z_deserialize
function wasm_z_deserialize(caml_deserialize_uint_1, s, neg, count) {
  var z = 0n;
  for (var i = 0; i < count / 4; i++) {
    var y = BigInt(caml_deserialize_uint_1(s));
    y |= BigInt(caml_deserialize_uint_1(s)) << 8n;
    y |= BigInt(caml_deserialize_uint_1(s)) << 16n;
    y |= BigInt(caml_deserialize_uint_1(s)) << 24n;
    z |= y << BigInt(32 * i);
  };
  if (neg) z = -z;
  return z;
}

//If: wasm
//Provides: wasm_z_positive const
function wasm_z_positive(z) {
  return z >= 0;
}
