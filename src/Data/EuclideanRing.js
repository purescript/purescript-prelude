export const intDegree = function (x) {
  return Math.min(Math.abs(x), 2147483647);
};

// See the Euclidean definition in
// https://en.m.wikipedia.org/wiki/Modulo_operation.
export const intDiv = function (x) {
  return function (y) {
    if (y === 0) return 0;
    // `bottom / -1` is one past the 32-bit range, so wrap it like the other
    // `Int` operations (see `Data.Semiring` and `Data.Ring`).
    return (y > 0 ? Math.floor(x / y) : -Math.floor(x / -y)) | 0;
  };
};

export const intMod = function (x) {
  return function (y) {
    if (y === 0) return 0;
    var yy = Math.abs(y);
    return ((x % yy) + yy) % yy;
  };
};

export const numDiv = function (n1) {
  return function (n2) {
    return n1 / n2;
  };
};
