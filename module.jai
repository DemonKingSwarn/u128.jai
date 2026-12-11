u128 :: struct {
    lo: u64;
    hi: u64;
}

make_u128 :: (lo: u64, hi: u64 = 0) -> u128 {
    r: u128;
    r.lo = lo;
    r.hi = hi;
    return r;
}

operator + :: (a: u128, b: u128) -> u128 {
    r: u128;
    r.lo = a.lo + b.lo;
    carry: u64 = ifx r.lo < a.lo then cast(u64)1 else cast(u64)0;
    r.hi = a.hi + b.hi + carry;
    return r;
}

operator - :: (a: u128, b: u128) -> u128 {
    r: u128;
    r.lo = a.lo - b.lo;
    borrow: u64 = ifx a.lo < b.lo then cast(u64)1 else cast(u64)0;
    r.hi = a.hi - b.hi - borrow;
    return r;
}

operator == :: (a: u128, b: u128) -> bool {
    return a.lo == b.lo && a.hi == b.hi;
}

operator < :: (a: u128, b: u128) -> bool {
    if a.hi != b.hi return a.hi < b.hi;
    return a.lo < b.lo;
}

operator > :: (a: u128, b: u128) -> bool {
    if a.hi != b.hi return a.hi > b.hi;
    return a.lo > b.lo;
}

operator <= :: (a: u128, b: u128) -> bool { return !(a > b); }
operator >= :: (a: u128, b: u128) -> bool { return !(a < b); }
operator != :: (a: u128, b: u128) -> bool { return !(a == b); }

// 64x64 -> 128 multiply using 32-bit limbs
mul_u64 :: (a: u64, b: u64) -> u128 {
    MASK :: 0xFFFF_FFFF;
    a0 := a & MASK;  a1 := a >> 32;
    b0 := b & MASK;  b1 := b >> 32;

    p00 := a0 * b0;
    p01 := a0 * b1;
    p10 := a1 * b0;
    p11 := a1 * b1;

    mid := (p00 >> 32) + (p01 & MASK) + (p10 & MASK);

    r: u128;
    r.lo = (p00 & MASK) | (mid << 32);
    r.hi = p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32);
    return r;
}

operator * :: (a: u128, b: u128) -> u128 {
    r := mul_u64(a.lo, b.lo);
    r.hi += a.lo * b.hi + a.hi * b.lo;   // wraps mod 2^128, as expected
    return r;
}

operator + :: (a: u128, b: u64) -> u128 #symmetric { return a + make_u128(b); }
operator * :: (a: u128, b: u64) -> u128 #symmetric { return a * make_u128(b); }

divmod :: (a: u128, b: u128) -> quotient: u128, remainder: u128 {
    assert(b != make_u128(0), "u128 division by zero");
    if a < b return .{}, a;
    if a.hi == 0 && b.hi == 0  return make_u128(a.lo / b.lo), make_u128(a.lo % b.lo);

    q, r: u128;
    i: s64 = 127;
    while i >= 0 {
        r = r << 1;
        r.lo |= (a >> cast(u64) i).lo & 1;
        q = q << 1;
        if r >= b { r = r - b; q.lo |= 1; }
        i -= 1;
    }
    return q, r;
}

operator / :: (a: u128, b: u128) -> u128 { q, _ := divmod(a, b); return q; }
operator % :: (a: u128, b: u128) -> u128 { _, r := divmod(a, b); return r; }

operator << :: (a: u128, n: u64) -> u128 {
    if n == 0 return a;
    if n >= 128 return .{};
    if n >= 64 return make_u128(0, a.lo << (n - 64));
    return make_u128(a.lo << n, (a.hi << n) | (a.lo >> (64 - n)));
}

operator >> :: (a: u128, n: u64) -> u128 {
    if n == 0 return a;
    if n >= 128 return .{};
    if n >= 64 return make_u128(a.hi >> (n - 64), 0);
    return make_u128((a.lo >> n) | (a.hi << (64 - n)), a.hi >> n);
}

to_string :: (x: u128) -> string {
    if x.hi == 0 return sprint("%", x.lo);
    TEN19 : u64 : 10_000_000_000_000_000_000;
    q, r := divmod(x, make_u128(TEN19));
    return sprint("%1%2", to_string(q), formatInt(r.lo, minimum_digits = 19));
}

#import "Basic";
