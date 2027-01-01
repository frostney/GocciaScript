//! Finds the package of libgoccia that GOCCIA_DIR names, for the compiler and for the program when it starts.

fn main() {
    println!("cargo:rerun-if-env-changed=GOCCIA_DIR");
    let package = std::env::var("GOCCIA_DIR").expect("GOCCIA_DIR names the unpacked package of libgoccia");
    println!("cargo:rustc-link-search=native={package}/lib");
    // a program that you give to others looks beside itself instead: -Wl,-rpath,$ORIGIN
    println!("cargo:rustc-link-arg=-Wl,-rpath,{package}/lib");
}
