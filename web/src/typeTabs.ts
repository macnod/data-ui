export interface TabType {
  name: string
  category: 'user' | 'system' | 'settings'
  hideTab?: boolean
}

// Explicit URLs resolve against the full /api/types response. Only
// tab rendering and automatic navigation use the narrower set.
export function isHomeTab(t: TabType) {
  return t.category === 'user' && !t.hideTab
}

export function landingType(
  types: TabType[], landing: unknown, source: 'login' | 'home'
) {
  const visible = types.filter(t => !t.hideTab)
  return visible.find(t => t.name === landing)
    ?? visible.find(isHomeTab)
    ?? (source === 'login' ? visible[0] : undefined)
}
