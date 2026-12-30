//! Says what C's `long double` is on the target, which GNU R accumulates sums and means in:
//! `x87` where the 80-bit unit can run the loops, and `long_double_is_double` on Apple's ARM
//! machines, whose `long double` is a plain double. `RU_LONG_DOUBLE=double` builds the latter
//! anywhere, to compare with a GNU R configured with `--disable-long-double`.

use std::env;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed=RU_LONG_DOUBLE");
    println!("cargo:rustc-check-cfg=cfg(x87)");
    println!("cargo:rustc-check-cfg=cfg(long_double_is_double)");
    println!("cargo:rustc-check-cfg=cfg(fused_products)");
    let target = |name: &str| env::var(name).unwrap_or_default();
    let architecture = target("CARGO_CFG_TARGET_ARCH");
    let apple = target("CARGO_CFG_TARGET_VENDOR") == "apple";
    if env::var("RU_LONG_DOUBLE").is_ok_and(|kind| kind == "double")
        || (architecture == "aarch64" && apple)
    {
        println!("cargo:rustc-cfg=long_double_is_double");
    } else if architecture == "x86_64" && target("CARGO_CFG_TARGET_OS") != "windows" {
        println!("cargo:rustc-cfg=x87");
    }
}
