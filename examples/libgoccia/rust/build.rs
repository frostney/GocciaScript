//! Finds the package of libgoccia that GOCCIA_DIR names, for the compiler and for the program when it starts.

fn main() {
    println!("cargo:rerun-if-env-changed=GOCCIA_DIR");
    let package = std::env::var("GOCCIA_DIR").expect("GOCCIA_DIR names the unpacked package of libgoccia");
    println!("cargo:rustc-link-search=native={package}/lib");
    // Windows looks for a DLL in the directories of PATH: add the package's bin to it. Elsewhere the program knows the
    // place. One that you give to others looks beside itself instead: -Wl,-rpath,$ORIGIN, or @loader_path on macOS
    if std::env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("windows") {
        println!("cargo:rustc-link-arg=-Wl,-rpath,{package}/lib");
    }
}
