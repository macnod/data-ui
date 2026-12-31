// settingsRead — the ordering rule of the settings read behind
// fetchAndApplyCssVariables in App.tsx (the backlog item "Timestamp
// display format"): the latest read lands, and nothing lands once the
// reader is invalidated.
//
// Pure and DOM-free, so settingsRead.test.mjs runs it on deferred
// promises. Three call sites start a read — session restore,
// completeLogin and returnToLanding (Settings Submit / Cancel and
// Home) — and replies arrive in network order, not issue order. With
// no rule a late reply overwrote a newer one: a Home reply landing
// after a saved Timestamp Format put the old value back in every
// list cell, and a reply landing after logout re-applied the signed-
// out user's settings. The reader numbers its reads; a reply lands
// only while its read is still the newest and nothing has
// invalidated the reader since — logout and auth failure do, beside
// their reset.
//
// Outcomes of read():
// - 'applied':    the reply landed.
// - 'superseded': a newer read had started, or invalidate() ran,
//                 before the reply arrived. Nothing is applied.
// - 'empty':      a non-ok reply, or no result object. Nothing to
//                 apply.
// - 'failed':     the fetch threw (apiFetch's 'Not authenticated', a
//                 network error). Nothing to apply.

export type SettingsResult = Record<string, unknown>
export type SettingsReadOutcome =
  'applied' | 'superseded' | 'empty' | 'failed'

export function createSettingsReader(
  fetchResult: () => Promise<SettingsResult | null>,
  apply: (result: SettingsResult) => void
) {
  let generation = 0
  return {
    async read(): Promise<SettingsReadOutcome> {
      const mine = ++generation
      let result: SettingsResult | null
      try {
        result = await fetchResult()
      } catch {
        return 'failed'
      }
      if (mine !== generation) return 'superseded'
      if (!result) return 'empty'
      apply(result)
      return 'applied'
    },
    // Logout and auth failure: a read still in flight lands nowhere.
    invalidate(): void {
      generation++
    }
  }
}
