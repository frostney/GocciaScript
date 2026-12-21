// Fails to load: an enum may not have two members of the same name. The first
// statement records whether any of this module ran.
globalThis.duplicateMemberEnumRan = true;

export enum Duplicate {
  A = 1,
  A = 2
}
