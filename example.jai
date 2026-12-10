karatsuba :: (x: u64, y: u64) -> u128 {
	if (x < 10 || y < 10) {
		return  make_u128(x) * make_u128(y);
	}

	bits := 0;
	v := max(x, y);
	while v > 0 {
		bits += 1;
		v >>= 1;
	}

	h := cast(u64)(bits / 2);
	mask := (cast(u64)(1) << h) - 1;

	x1, x0 := x >> h, x & mask;
	y1, y0 := y >> h, y & mask;

	z0 := karatsuba(x0, y0);
	z2 := karatsuba(x1, y1);
	z1 := karatsuba(x0 + x1, y0 + y1) - z0 - z2;

	return (z2 << (2*h)) + (z1 << h) + z0;
}

max :: (x: u64, y: u64) -> u64 {
    if x > y then return x;
    return y;
}

main :: () {
	k := karatsuba(0xffffffffffffffff, 0xffffffffffffffff);
	print("%\n", k);
}

#import,file "u128.jai";
#import "Basic";
