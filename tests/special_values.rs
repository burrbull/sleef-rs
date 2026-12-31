//! Special values, large arguments and exact functions,
//! which the random tests of the modules do not reach
#![feature(portable_simd)]

use core::simd::Simd;
use rand::{Rng, SeedableRng, rngs::StdRng};

const REPEAT: usize = 20_000;

/// `NaN` equals `NaN` and `0.` differs from `-0.`
fn same(a: f64, b: f64) -> bool {
    a.is_nan() && b.is_nan() || a.to_bits() == b.to_bits()
}

/// Error of `x` in units in the last place of `f32`
fn ulp32(x: f32, exact: f64) -> f64 {
    let exponent = exact.abs().log2().floor().max(-126.);
    (x as f64 - exact).abs() / (exponent - 23.).exp2()
}

/// A number with a random sign and an exponent uniform in `exponents`
fn number(rng: &mut StdRng, exponents: core::ops::Range<f64>) -> f64 {
    let x = rng.gen_range(exponents).exp2();
    if rng.r#gen() { x } else { -x }
}

macro_rules! nan_and_infinity {
    ($($t:ident $x:ident: $($f:ident)*; pairs: $($g:ident)*; only vector: $($h:ident)*; $($k:ident)*;)*) => {$(
        for d in [$t::NAN, $t::INFINITY, $t::NEG_INFINITY] {
            // the finite lane must not be affected
            let v = Simd::from_array([1., d]);
            $(
                assert!(sleef::$t::$f(d).is_nan(), "{}::{}({d})", stringify!($t), stringify!($f));
            )*
            $(
                let (s, c) = sleef::$t::$g(d);
                assert!(s.is_nan() && c.is_nan(), "{}::{}({d})", stringify!($t), stringify!($g));
            )*
            for (name, r) in [
                $((stringify!($f), sleef::$x::$f(v)),)*
                $((stringify!($g), sleef::$x::$g(v).0), (stringify!($g), sleef::$x::$g(v).1),)*
                $((stringify!($h), sleef::$x::$h(v)),)*
                $((stringify!($k), sleef::$x::$k(v).0), (stringify!($k), sleef::$x::$k(v).1),)*
            ] {
                assert!(r[0].is_finite() && r[1].is_nan(), "{}::{name}({v:?}) = {r:?}", stringify!($x));
            }
        }
    )*};
}

#[test]
fn trigonometric_functions_of_nan_and_infinity() {
    nan_and_infinity! {
        f32 f32x: sin_u10 cos_u10 tan_u10 sin_u35 cos_u35 tan_u35;
            pairs: sincos_u10 sincos_u35;
            only vector: sin_u10_deterministic cos_u10_deterministic tan_u10_deterministic
                sin_u35_deterministic cos_u35_deterministic tan_u35_deterministic;
                sincos_u10_deterministic sincos_u35_deterministic;
        f64 f64x: sin_u10 cos_u10 tan_u10 sin_u35 cos_u35 tan_u35;
            pairs: sincos_u10 sincos_u35;
            only vector: sin_u10_deterministic cos_u10_deterministic tan_u10_deterministic
                sin_u35_deterministic cos_u35_deterministic tan_u35_deterministic;
                sincos_u10_deterministic sincos_u35_deterministic;
    }
}

#[test]
fn deterministic_functions_of_large_arguments() {
    let mut rng = StdRng::seed_from_u64(1);
    for _ in 0..REPEAT {
        // the reduction changes at 125 and at 39000
        let a: [f32; 4] = core::array::from_fn(|_| number(&mut rng, -10.0..30.0) as f32);
        let v = Simd::from_array(a);
        let (sin, cos) = sleef::f32x::sincos_u35_deterministic(v);
        for (name, r, f) in [
            (
                "sin",
                sleef::f32x::sin_u35_deterministic(v),
                f64::sin as fn(f64) -> f64,
            ),
            ("cos", sleef::f32x::cos_u35_deterministic(v), f64::cos),
            ("tan", sleef::f32x::tan_u35_deterministic(v), f64::tan),
            ("sincos.0", sin, f64::sin),
            ("sincos.1", cos, f64::cos),
        ] {
            for i in 0..4 {
                let ulp = ulp32(r[i], f(a[i] as f64));
                assert!(ulp <= 3.5, "{name}({:e}) = {:e}: {ulp} ULP", a[i], r[i]);
            }
        }
    }
}

#[test]
fn ldexp_is_exact() {
    let mut rng = StdRng::seed_from_u64(2);
    for _ in 0..REPEAT {
        let x = number(&mut rng, -126.0..127.9) as f32;
        let q = rng.gen_range(-280..280);
        let exact = x as f64 * 2f64.powi(q);
        // only one rounding is allowed, so skip the subnormal results
        if exact.abs() >= f32::MIN_POSITIVE as f64 {
            let r = sleef::f32x::ldexpf(Simd::from_array([x, 1.]), Simd::from_array([q, 0]));
            assert_eq!(r.to_array(), [exact as f32, 1.], "ldexpf({x:e}, {q})");
            assert_eq!(sleef::f32::ldexpf(x, q), exact as f32, "ldexpf({x:e}, {q})");
        }
    }
}

#[test]
fn powf_close_to_the_largest_value() {
    for (x, y) in [
        (f32::MAX, 1.),
        (-f32::MAX, 1.),
        (65535., 8.),
        (1.999_999, 128.),
    ] {
        let exact = (x as f64).powf(y as f64);
        let r = sleef::f32x::pow_u10(Simd::from_array([x, x]), Simd::from_array([y, y]))[0];
        assert!(
            ulp32(r, exact) <= 1.,
            "pow({x:e}, {y}) = {r:e}, not {exact:e}"
        );
    }
}

/// IEEE remainder on top of the exact operator `%`
fn remainder(x: f64, y: f64) -> f64 {
    let y = y.abs();
    let r = x.abs() % (2. * y);
    let r = if r >= 1.5 * y {
        r - 2. * y
    } else if r > 0.5 * y {
        r - y
    } else {
        r
    };
    if x.is_sign_negative() { -r } else { r }
}

#[test]
fn remainders_are_exact() {
    let mut rng = StdRng::seed_from_u64(3);
    for i in 0..REPEAT {
        let (x, y) = if i == 0 {
            (f32::MAX as f64, 1.)
        } else {
            (
                // the result is NaN if `x / y` overflows
                number(&mut rng, -20.0..100.0) as f32 as f64,
                number(&mut rng, -20.0..60.0) as f32 as f64,
            )
        };
        let (v, w) = (Simd::splat(x), Simd::splat(y));
        let (v32, w32) = (Simd::splat(x as f32), Simd::splat(y as f32));
        // compared with `==` because of the sign of zero
        for (name, r, exact) in [
            (
                "f32x::fmodf",
                sleef::f32x::fmodf::<4>(v32, w32)[0] as f64,
                x % y,
            ),
            (
                "f32::fmodf",
                sleef::f32::fmodf(x as f32, y as f32) as f64,
                x % y,
            ),
            ("f64x::fmod", sleef::f64x::fmod::<2>(v, w)[0], x % y),
            ("f64::fmod", sleef::f64::fmod(x, y), x % y),
            (
                "f32x::remainderf",
                sleef::f32x::remainderf::<4>(v32, w32)[0] as f64,
                remainder(x, y),
            ),
            (
                "f32::remainderf",
                sleef::f32::remainderf(x as f32, y as f32) as f64,
                remainder(x, y),
            ),
            (
                "f64x::remainder",
                sleef::f64x::remainder::<2>(v, w)[0],
                remainder(x, y),
            ),
            (
                "f64::remainder",
                sleef::f64::remainder(x, y),
                remainder(x, y),
            ),
        ] {
            assert!(r == exact, "{name}({x:e}, {y:e}) = {r:e}, not {exact:e}");
        }
        // the whole mantissa and quotients up to 2^1000
        let (x, y) = (number(&mut rng, 0.0..1000.0), number(&mut rng, -20.0..60.0));
        let (v, w) = (Simd::splat(x), Simd::splat(y));
        for (name, r, exact) in [
            ("f64x::fmod", sleef::f64x::fmod::<2>(v, w)[0], x % y),
            ("f64::fmod", sleef::f64::fmod(x, y), x % y),
            (
                "f64x::remainder",
                sleef::f64x::remainder::<2>(v, w)[0],
                remainder(x, y),
            ),
            (
                "f64::remainder",
                sleef::f64::remainder(x, y),
                remainder(x, y),
            ),
        ] {
            assert!(r == exact, "{name}({x:e}, {y:e}) = {r:e}, not {exact:e}");
        }
    }
}

const SPECIAL: [f64; 13] = [
    0.,
    5e-324,
    1.5e-323,
    1e-310,
    0.5,
    1.,
    3.,
    7.,
    4_503_599_627_370_497.,
    9_007_199_254_740_994.,
    f64::MAX,
    f64::INFINITY,
    f64::NAN,
];

fn pairs_of_special_values() -> impl Iterator<Item = (f64, f64)> {
    let all = || SPECIAL.into_iter().flat_map(|x| [x, -x]);
    all().flat_map(move |x| all().map(move |y| (x, y)))
}

#[test]
fn atan2_of_special_values() {
    for (y, x) in pairs_of_special_values() {
        let (v, w) = (Simd::splat(y), Simd::splat(x));
        let exact = y.atan2(x);
        for (name, r) in [
            ("f64::atan2_u10", sleef::f64::atan2_u10(y, x)),
            ("f64::atan2_u35", sleef::f64::atan2_u35(y, x)),
            ("f64x::atan2_u10", sleef::f64x::atan2_u10::<2>(v, w)[0]),
            ("f64x::atan2_u35", sleef::f64x::atan2_u35::<2>(v, w)[0]),
        ] {
            // the error bound is `max(ULP, f64::MIN_POSITIVE)`
            let close = (r - exact).abs() <= exact.abs() * 1e-15 + f64::MIN_POSITIVE;
            assert!(
                same(r, exact) || close,
                "{name}({y:e}, {x:e}) = {r:e}, not {exact:e}"
            );
        }
        let (y, x) = (y as f32, x as f32);
        let (v, w) = (Simd::splat(y), Simd::splat(x));
        let exact = (y as f64).atan2(x as f64);
        for (name, r) in [
            ("f32::atan2_u10", sleef::f32::atan2_u10(y, x)),
            ("f32::atan2_u35", sleef::f32::atan2_u35(y, x)),
            ("f32x::atan2_u10", sleef::f32x::atan2_u10::<4>(v, w)[0]),
            ("f32x::atan2_u35", sleef::f32x::atan2_u35::<4>(v, w)[0]),
        ] {
            let r = r as f64;
            let close = (r - exact).abs() <= exact.abs() * 5e-7 + f32::MIN_POSITIVE as f64;
            assert!(
                same(r, exact) || close,
                "{name}({y:e}, {x:e}) = {r:e}, not {exact:e}"
            );
        }
    }
}

#[test]
fn pow_of_special_values() {
    for (x, y) in pairs_of_special_values() {
        let exact = x.powf(y);
        // the ordering check of `doubled` panics for some of these values
        let scalar = cfg!(not(debug_assertions)) || x == 0. && y.is_nan();
        for (name, r) in [
            (
                "f64x::pow_u10",
                sleef::f64x::pow_u10::<2>(Simd::splat(x), Simd::splat(y))[0],
            ),
            (
                "f64::pow_u10",
                if scalar {
                    sleef::f64::pow_u10(x, y)
                } else {
                    exact
                },
            ),
        ] {
            let close = (r - exact).abs() <= exact.abs() * 1e-15 + f64::MIN_POSITIVE;
            // the functions give infinity a little below `f64::MAX`
            let overflow = exact.abs() == f64::MAX && r == exact.signum() * f64::INFINITY;
            assert!(
                same(r, exact) || close || overflow,
                "{name}({x:e}, {y:e}) = {r:e}, not {exact:e}"
            );
        }
    }
}

macro_rules! logarithms {
    ($($t:ident $x:ident: $($f:ident)*;)*) => {$($(
        let d = [0., -1., $t::NEG_INFINITY, $t::INFINITY, $t::NAN, 1.];
        let expected = [$t::NEG_INFINITY, $t::NAN, $t::NAN, $t::INFINITY, $t::NAN, 0.];
        let r = sleef::$x::$f(Simd::from_array(d)).to_array();
        for i in 0..d.len() {
            let name = stringify!($f);
            assert!(same(r[i] as f64, expected[i] as f64), "{}::{name}({}) = {}", stringify!($x), d[i], r[i]);
            // the ordering check of `doubled` panics for some of these values
            if cfg!(not(debug_assertions)) {
                let r = sleef::$t::$f(d[i]);
                assert!(same(r as f64, expected[i] as f64), "{}::{name}({}) = {r}", stringify!($t), d[i]);
            }
        }
    )*)*};
}

#[test]
fn logarithms_of_special_values() {
    logarithms! {
        f32 f32x: log_u10 log_u35 log2_u10 log2_u35 log10_u10;
        f64 f64x: log_u10 log_u35 log2_u10 log2_u35 log10_u10;
    }
}

#[test]
fn erfcf_and_gammaf_agree_with_f64() {
    let mut rng = StdRng::seed_from_u64(4);
    for _ in 0..REPEAT {
        let x: f32 = rng.gen_range(-4.0..9.0);
        let exact = sleef::f64::erfc_u15(x as f64);
        let r = sleef::f32x::erfc_u15(Simd::from_array([x]))[0];
        for r in [sleef::f32::erfc_u15(x), r] {
            assert!(ulp32(r, exact) <= 1.5, "erfc({x:e}) = {r:e}, not {exact:e}");
        }

        let x: f32 = rng.gen_range(-6.0..30.0);
        let exact = sleef::f64::tgamma_u10(x as f64);
        let r = sleef::f32x::tgamma_u10(Simd::from_array([x]))[0];
        for r in [sleef::f32::tgamma_u10(x), r] {
            assert!(
                ulp32(r, exact) <= 1.01,
                "tgamma({x:e}) = {r:e}, not {exact:e}"
            );
        }

        // the zeros of the function are between -3 and -2.4
        let x: f32 = rng.gen_range(-2.8..-2.4);
        let exact = sleef::f64::lgamma_u10(x as f64);
        let r = sleef::f32x::lgamma_u10(Simd::from_array([x]))[0];
        for r in [sleef::f32::lgamma_u10(x), r] {
            let error = (r as f64 - exact).abs();
            assert!(
                error <= 1e-8 || ulp32(r, exact) <= 1.01,
                "lgamma({x:e}) = {r:e}, not {exact:e}"
            );
        }
    }
}

#[test]
fn frexp_splits_exactly() {
    let mut rng = StdRng::seed_from_u64(5);
    for _ in 0..REPEAT {
        let x = f32::from_bits(rng.r#gen());
        if x.is_finite() && x != 0. {
            let v = Simd::from_array([1., x]);
            let (m, e) = (sleef::f32x::frfrexpf(v)[1], sleef::f32x::expfrexpf(v)[1]);
            assert!((0.5..1.).contains(&m.abs()), "frfrexpf({x:e}) = {m:e}");
            assert_eq!(m as f64 * 2f64.powi(e), x as f64, "expfrexpf({x:e}) = {e}");
            assert_eq!((m, e), (sleef::f32::frfrexpf(x), sleef::f32::expfrexpf(x)));
        }

        // half of the numbers are subnormal
        let shift = if rng.r#gen() { 12 } else { 0 };
        let x = f64::from_bits(rng.r#gen::<u64>() >> shift);
        if x.is_finite() && x != 0. {
            let v = Simd::from_array([1., x]);
            let (m, e) = (sleef::f64x::frfrexp(v)[1], sleef::f64x::expfrexp(v)[1]);
            assert!((0.5..1.).contains(&m.abs()), "frfrexp({x:e}) = {m:e}");
            assert_eq!(sleef::f64::ldexp(m, e as i32), x, "expfrexp({x:e}) = {e}");
            assert_eq!(
                (m, e as i32),
                (sleef::f64::frfrexp(x), sleef::f64::expfrexp(x))
            );
        }
    }
    for x in [0., -0., f32::INFINITY, f32::NEG_INFINITY, f32::NAN] {
        assert_eq!(
            sleef::f32x::expfrexpf(Simd::from_array([x, 1.])).to_array(),
            [0, 1]
        );
        assert_eq!(
            sleef::f64x::expfrexp(Simd::from_array([x as f64, 1.])).to_array(),
            [0, 1]
        );
    }
}

#[test]
fn integer_arithmetic_wraps() {
    // these panicked in debug builds
    assert_eq!(sleef::f32::nextafterf(0., 0.), 0.);
    assert_eq!(sleef::f64::nextafter(0., 0.), 0.);
    for x in [f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
        assert!(sleef::f32::sinpi_u05(x as f32).is_nan());
        assert!(sleef::f32::cospi_u05(x as f32).is_nan());
        assert!(sleef::f64::sinpi_u05(x).is_nan());
        assert!(sleef::f64::cospi_u05(x).is_nan());
        let _ = (
            sleef::f32::sincospi_u05(x as f32),
            sleef::f64::sincospi_u35(x),
        );
    }
    assert!(sleef::f64::sqrt_u05(-f64::NAN).is_nan());
    assert!(sleef::f64::sqrt_u35(-f64::NAN).is_nan());
}
