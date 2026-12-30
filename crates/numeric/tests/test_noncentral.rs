//! The noncentral distributions, `ptukey` and `phyper` against every bit of what GNU R 4.6.2
//! gives (`noncentral.R` writes the table).

use numeric::rmath::*;

/// Reads C's `%a` form, and R's names for the special values.
fn hex(text: &str) -> f64 {
    let (sign, digits) = match text.strip_prefix('-') {
        Some(rest) => (-1.0, rest),
        None => (1.0, text),
    };
    match digits {
        "Inf" => return sign * f64::INFINITY,
        "NaN" | "NA" => return f64::NAN,
        _ => {}
    }
    let (mantissa, power) = digits[2..].split_once('p').expect("an exponent");
    let (whole, fraction) = mantissa.split_once('.').unwrap_or((mantissa, ""));
    let bits = u64::from_str_radix(&format!("{whole}{fraction}"), 16).expect("hex digits");
    let power: i32 = power.parse::<i32>().expect("a power") - 4 * fraction.len() as i32;
    // In two steps, so a subnormal result rounds once and the power itself stays in range.
    sign * bits as f64 * 2f64.powi(power / 2) * 2f64.powi(power - power / 2)
}

// The recorded values come from a build with an 80-bit `long double`.
#[cfg_attr(long_double_is_double, ignore)]
#[test]
fn matches_gnu_r_bit_for_bit() {
    let mut wrong = Vec::new();
    let mut count = 0;
    for line in include_str!("noncentral.tsv").lines() {
        let mut fields = line.split('\t');
        let (name, arguments, expected) = (
            fields.next().unwrap(),
            fields.next().unwrap(),
            hex(fields.next().unwrap()),
        );
        let a: Vec<f64> = arguments.split(' ').map(hex).collect();
        let (function, tag) = name.split_once('.').unwrap_or((name, "lp"));
        let (lower, log) = (tag.starts_with('l'), tag.ends_with('l'));
        let value = match function {
            "dchisq" => dnchisq(a[0], a[1], a[2], false),
            "pchisq" => pnchisq(a[0], a[1], a[2], lower, log),
            "qchisq" => qnchisq(a[0], a[1], a[2], lower, log),
            "dbeta" => dnbeta(a[0], a[1], a[2], a[3], false),
            "pbeta" => pnbeta(a[0], a[1], a[2], a[3], lower, log),
            "qbeta" => qnbeta(a[0], a[1], a[2], a[3], lower, log),
            "pt" => pnt(a[0], a[1], a[2], lower, log),
            "qt" => qnt(a[0], a[1], a[2], lower, log),
            "ptukey" => ptukey(a[0], 1.0, a[1], a[2], lower, log),
            "phyper" => phyper(a[0], a[1], a[2], a[3], lower, log),
            _ => panic!("unknown function {name}"),
        };
        count += 1;
        if value != expected && !(value.is_nan() && expected.is_nan()) {
            wrong.push(format!("{name}{a:?}: {value:e}, GNU R {expected:e}"));
        }
    }
    assert!(
        wrong.is_empty(),
        "{} of {count} values differ:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}
