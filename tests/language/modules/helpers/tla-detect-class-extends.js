const log =
  globalThis.__gocciaTLADetectLog || (globalThis.__gocciaTLADetectLog = []);

class Base {
  kind() {
    return "extended";
  }
}

class Derived extends (await Promise.resolve(Base)) {}
log.push("class-extends");

export const value = new Derived().kind();
