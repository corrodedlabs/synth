// Loads the error reporter once the page is idle, so it never competes with the first paint or tap.
// main.ts imports this first: an error while the game starts then can't stop the reporter from loading.
const load = () => {
  void import("./sentry").catch(() => {
    // blocked or offline: the game plays on without it
  });
};
if ("requestIdleCallback" in window) {
  window.requestIdleCallback(load, { timeout: 2500 });
} else {
  setTimeout(load, 1500);
}
