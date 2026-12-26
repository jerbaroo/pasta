# Pasta: composable components and reliable updates

Keep the component model small: a component reads its slice of state and
submits a transformation of that slice. The runtime applies each transformation
to the latest application state, even when the callback came from an older
render. Make this guarantee testable before adding local state or subscriptions.

## 1. Make the two-counter example a regression test

Replace the placeholder in `test/Test/Main.purs` with tests for state updates
and rendering. Use the `foo` and `bar` counters from `src/Main.purs`, starting
both at zero so equal values cannot hide identity bugs.

- In `Pasta.Cook`, persist the updated state with `setState` and the new
  virtual DOM with `setVDom`. Save them once per successful update, independent
  of how many DOM instructions the strategy emits.
- In `Pasta.Run.Flat`, thread the listener ID supply through parents and
  siblings in a deterministic order. Build the current render's handler map
  afresh and unregister handlers that are no longer used.
- Keep `UpdateState s = (s -> s) -> Effect Unit`. Update the README examples
  and document when state is committed and when rendering occurs.

**Check:** Invoke the same `foo` callback twice, then increment `bar`. Expect
`{ foo: 2, bar: 1 }`. Verify that the parent and both children have distinct
handlers and that repeated renders do not grow the handler registry.

## 2. Verify server rendering and browser startup

- Fix container closing tags in `Pasta.Element`. Escape text and attribute
  values in their respective HTML contexts.
- Use the `SSRState` codec consistently when writing and reading initial
  state. Embed serialized data safely and report decoding failures.
- Reuse the server-rendered DOM on startup. Ensure the browser registers the
  same handler IDs that the server emitted for the same tree.

**Check:** Regenerate `index-ssr.out.html`. In a browser, verify the counters
are siblings, the first render preserves the existing DOM, and both counters
work independently. Repeat with client-only initialization. Include a state
round trip with quotes, angle brackets and `</script>` in a string.

## 3. Make child composition easier to use

Add a lens-based helper alongside the existing getter/setter `child`. Keep
the update logic in one place: read the child from the latest parent, apply
the transformation, then write the result into that same parent.

```purescript
-- Proposed API
app = component options \_ _ ->
  div [] []
    [ childAt _foo counter
    , childAt _bar counter
    ]
```

Port the example and test nested projections. Updating a grandchild must
preserve unrelated changes made since the callback was created.

## 4. Separate component identity from rendering optimizations

- Scope keys to siblings under a parent. Use position for unkeyed children
  and require stable keys for reorderable lists. Diagnose duplicate keys.
- Replace `(key, stateHash)` as the component identity. Keep the full-render
  strategy as the reference implementation. Defer caching until measurements
  justify it; a matching hash alone cannot establish that handlers are reusable.
- Keep `Run`, `Render` and `Strategy` separate. Use a second implementation
  to test the interface before generalizing it further.

**Check:** Reorder two keyed counters with identical values. Each callback
must still update the intended record. Removing a counter must release its
handlers.

## 5. Prototype local state and effect cleanup

Start with a dropdown whose selection belongs to the parent and whose open
state belongs to the dropdown. Preserve local state across renders of the
same component and discard it on removal or key change.

Use one subscription to exercise lifecycle behavior. Start it on mount,
cancel it when its input changes or the component disappears, and ignore
late results. Run effects only in the browser. Define how `onUpdate` fits
this lifecycle before enabling it.

**Check:** Mount, reorder and remove two dropdowns. Verify that open state
follows each key and each subscription is cancelled exactly once. Use a
fake data source so the test requires neither a database nor an FRP library.
