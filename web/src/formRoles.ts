// formRoles — the seed rule for a new row's roles (the backlog
// item "Add and Reply forms pre-check the public role").
//
// Pure and dependency-free, so formRoles.test.mjs runs it on plain
// arrays (the region.ts / formFocus.ts pattern). No React, no fetch,
// no App state. The Add form and the journal's Add and Reply panel
// (RegionPanel) in App.tsx both seed from it.
//
// The rule: the forms pre-tick every role a type's :type-roles
// declares — the system's one bridge from a type's roles onto its
// rows — but never the one role that publishes a row. Until this
// rule both forms copied the list envelope's type-roles as it
// stood, so wherever a type declared public a row added by hand was
// born readable by every user and by the anonymous guest, with no
// review. A row added by hand is now private until a person ticks
// public: the Roles box still lists it, unticked.

// The one role the forms never pre-tick. "public" is a reserved
// base role name (lisp/model.lisp, *reserved-role-names*): every
// user holds it from birth and the anonymous guest holds it with
// them, so a row carrying it is readable by all of them.
export const PUBLISH_ROLE = 'public'

// What the Add form and the region panel seed from the list
// envelope's type-roles: the same entries in the same order, minus
// the publishing role. Every other entry passes through untouched,
// nested (role-name perm…) entries included — a filter, never a
// normalizer.
export function seedRoles<T>(typeRoles: readonly T[]): T[] {
  return typeRoles.filter(role => role !== PUBLISH_ROLE)
}
