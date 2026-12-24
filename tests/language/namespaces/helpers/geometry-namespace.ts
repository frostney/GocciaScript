export namespace Geometry {
  export const unit = 1;
  export const double = (n: number) => n * 2;
}

export namespace Geometry {
  export const half = (n: number) => n / 2;
}

namespace Internal {
  export const secret = "internal";
}

export const internalSecret = () => Internal.secret;
