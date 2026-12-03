// Shared chrome state between the site layout and the playground route so the
// playground can toggle fullscreen mode (hiding the site header & banner).

class PlaygroundChrome {
  fullscreen = $state(false)

  set(v: boolean) {
    this.fullscreen = v
  }

  toggle() {
    this.fullscreen = !this.fullscreen
  }
}

export const playgroundChrome = new PlaygroundChrome()
