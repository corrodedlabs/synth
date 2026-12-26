// Passes on an error the game caught and recovered from, as if nobody had caught it: Sentry listens for those,
// and so does the first script in index.html until Sentry has loaded. sentryScrub.ts cleans what is sent.
export function reportProblem(error: unknown) {
  const problem = error instanceof Error ? error : new Error("something other than an Error was thrown");
  if (typeof reportError === "function") reportError(problem);
  else setTimeout(() => { throw problem; });
}
