# Getting started with Plugins
Full reference of functions in [Extensions Functions](Extensions_functions.md)

### Plugin folder
Plugins are placed in the _plugin folder_. You can find out where it is in Trndi's settings:

![Window](../doc/img/ext.png)

### Plugin support
Trndi can be built without plugin support aswell; if so, the box is grayed-out:

> Official versions of Trndi support extensions on Windows and Linux (__amd64/x64__). Due to limitations in the engine Trndi uses, extensions are not supported on __arm__(64) platforms such as RaspberryPi and macOS.

![Window](../doc/img/no_ext.png)

# Creating/Installing a plugin
To create, or install, a plugin - create/move a ```.js``` file in/to the plugin folder. It will automatically load on the next start of Trndi.
> If you are using multiple users in Trndi, plugins will run independently, "sandboxed", per user.

The file name (lowercased, without `.js`) is the plugin's identity — it keys
the enable toggle and the stored permission decision. Two files whose names
differ only in letter case (`Test.js` and `test.js`, possible on
case-sensitive file systems) would collide, so Trndi loads only the first
one in alphabetical order and skips the other with a message; the settings
list marks the skipped file. Rename one of the files to load both.

# Writing an extension
 See the full reference of functions in [Extensions Functions](Extensions_functions.md)

# Preferred `Trndi` API (v2)
Extensions use the v2 facade on `Trndi`. It groups the supported extension API
into discoverable namespaces.

```javascript
const reading = Trndi.data.current();
const recent = Trndi.data.readings({ limit: 6 });
const prediction = Trndi.data.predict({ count: 6 });

console.log(Trndi.api.version);       // "2.0"
console.log(Trndi.api.permissions);   // e.g. ["data", "ui", "timers", "net"]
```

`Trndi.api` contains the API version, this extension's stable identifier,
granted permission names, and a `capabilities` object (`network`, `exec`, and
`storage`). Check `Trndi.permissions.has("net")` before optional features, or
use `Trndi.permissions.require("net")` to throw a clear error explaining how
to request it.

## Data and network

```javascript
const limits = Trndi.data.limits();
const stats = Trndi.data.statistics({ minutes: 24 * 60 });
const { values, confidence } = Trndi.data.predict({ count: 6 });

if (Trndi.permissions.has("net")) {
  const response = await Trndi.net.fetch("https://example.com/status");
  console.log(response.status);
}
```

`Trndi.data.*` delegates to the established reading/statistics methods and
therefore preserves their result shapes. `predict()` returns `{ values,
confidence }`; each value remains the legacy `[system, mgdl, mmol, timestamp]`
array. Unlike earlier releases, any count supported by the prediction engine is
returned instead of only counts up to five.

## Private extension storage

Extensions with the `settings` permission can keep private state without
building raw `extval.*` keys. Keys are automatically scoped to the extension
file's stable identifier:

```javascript
/*
@name Counter
@perms settings
*/
const previous = Number(Trndi.storage.get("count") || 0);
Trndi.storage.set("count", previous + 1);
// Trndi.storage.remove("count");
```

`Trndi.storage` is available only when `Trndi.api.capabilities.storage` is
true. Storage currently uses the same string settings backend as the legacy
`getSetting`/`setSetting` methods; `get`/`set` values are not automatically
JSON encoded. For structured state use the JSON wrappers:

```javascript
const state = Trndi.storage.getJSON("state", { runs: 0 }); // default on missing/corrupt
state.runs += 1;
Trndi.storage.setJSON("state", state);
```

## Events

Register listeners for Trndi's callbacks with `Trndi.on(event, fn)` /
`Trndi.off(event, fn)` instead of (or alongside) the classic named globals —
see [Extensions Functions](Extensions_functions.md#trndion--trndioff):

```javascript
Trndi.on("reading", () => console.push("new reading!"));
Trndi.on("alert", (kind, mgdl, mmol) => console.push(`alert: ${kind}`));
Trndi.on("connection", (status) => console.push(`backend: ${status}`));
Trndi.on("unload", () => Trndi.storage.setJSON("state", state));
```

Events: `reading`, `fetch`, `level`, `clock`, `dot`, `uxclick`, `alert`,
`snooze`, `connection`, `device`, `settings`, `wake` and `unload` — each
documented with its arguments under
[Callbacks](Extensions_functions.md#callbacks).

The v2 facade is the supported public API. Its implementation currently uses
the established bridge methods internally, but legacy global network shortcuts
(`asyncGet`, `asyncPost`, and `jsonGet`) are no longer exposed to extensions.

# Extension manifest
Each extension may begin with a `/* ... */` manifest comment. It must be the
first content in the file; a UTF-8 byte-order mark (BOM) and a single
compiler-emitted `"use strict";` line (TypeScript and Babel prepend one) are
allowed before it, but do not put a blank line, a `//` comment, or a shebang
first. The manifest supplies
the name shown by Trndi, copyright details, and requested permissions.

Use explicit directives for new extensions:

```javascript
/*
@name My Extension
@copyright (c) My Name
@version 1.0.0
@description A short description of the extension.
@homepage https://example.com/my-extension
@license MIT
@perms net
*/
```

`@name` and `@copyright` are shown by Trndi — in the permission prompt and in
the extension list in settings. `@version`, `@description`, `@homepage` and
`@license` are recorded but not displayed anywhere yet; declare them for
documentation and forward compatibility. `@perms` controls access and is
described below. Directives are case-insensitive and their values are free
text. Unknown directives or permission names make the manifest invalid and
prevent the extension from loading.

Asterisk decoration is stripped, so the common JSDoc-style block works too:

```javascript
/*
 * @name My Extension
 * @perms net
 */
```

Existing extensions remain compatible: the first non-empty manifest line is
used as the name and a line beginning with `(c)` or `copyright` is used as the
author/copyright value. Prefer the explicit directives for all new or updated
extensions.

If the block is not the very first thing in the file, Trndi finds no manifest
at all — it does not warn, the extension simply loads with no name, no
copyright and no permissions, and any promptable function fails at runtime with
`ReferenceError: fetch is not defined` (or similar). See
[Migrating older extensions](#migrating-older-extensions) below.

# TypeScript and editor type checking

The full extension API is described by a TypeScript declaration file,
[extensions/trndi.d.ts](extensions/trndi.d.ts). It covers the `Trndi.*`
methods, the v2 facade (`Trndi.data`, `Trndi.net`, `Trndi.storage`,
`Trndi.on`), and the engine's globals (`console`, timers, `runCMD`,
`setLimits`, `URL`, `crypto`, ...).

**Type checking plain JavaScript.** Copy `trndi.d.ts` into your extensions
folder and add a `jsconfig.json` next to it:

```json
{ "compilerOptions": { "checkJs": true, "target": "ES2022", "lib": ["ES2023"] } }
```

Editors such as VS Code then autocomplete and type-check the Trndi API inside
your `.js` extensions — no build step involved.

**Writing extensions in TypeScript.** Trndi itself only loads `.js`, but the
engine runs modern JavaScript (ES2023), so a TypeScript extension is just a
compile away:

```bash
tsc --target ES2022 --lib ES2023 --strict trndi.d.ts myextension.ts
```

Rules for the compiled file:

- Keep the manifest comment as the very first thing in the `.ts` source; tsc
  preserves leading comments by default (do not enable `removeComments`), and
  Trndi tolerates the `"use strict";` line tsc prepends to the output.
- Either compile to a single classic script (`--module none`) or keep
  `import`/`export` and compile with `--module es2022`: a file with static
  imports or exports is loaded as an [ES module](#es-modules). Use
  `lib: ["ES2023"]` without `"DOM"`; the DOM library declares browser APIs
  (like a global `fetch` and `document`) that do not exist in Trndi.
- Types are erased at compile time: they help while writing, but values from
  outside (settings, HTTP responses) still need runtime checks.

# Async code and top-level await
Extensions can use `await` directly at the top level of the script — when a
script fails to parse because of it, Trndi automatically re-evaluates it in
the engine's native async mode:

```javascript
/*
@name Release check
@perms net
*/
const res = await Trndi.net.fetch("https://api.github.com/repos/slicke/trndi/releases/latest");
console.log("status: " + res.status);
```

Top-level `function` declarations keep working as Trndi callbacks (like
`clockView`). Two caveats: callbacks assigned with `const`/`let` (e.g.
`const clockView = () => ...`) must be written as
`globalThis.clockView = () => ...` instead, and a rejection escaping a
top-level `await` is reported as an unhandled promise rejection — wrap risky
awaits in `try`/`catch`.

# ES modules
An extension can be split into several files. When the `.js` file in the
plugin folder contains a static `import` or an `export` declaration, Trndi
evaluates it as an ES module instead of a classic script:

```javascript
/*
@name Modular demo
*/
import Trndi, { data } from "trndi";
import { formatReading } from "./lib/format.js";

export function clockView() {
  return formatReading(data.current(), Trndi.getUnit());
}
```

```javascript
// lib/format.js
export function formatReading(reading, unit) {
  return reading ? `${reading.value} ${unit}` : "--";
}
```

How it works:

- **Only top-level `.js` files are extensions.** Trndi does not look into
  subfolders, so put shared modules in one — `lib/` is the convention. A
  helper placed next to the entry file would be loaded as an extension of its
  own, and importing it is refused: it runs under its own permissions, not
  the importer's.
- **Modules share the importer's permissions.** Every file in the
  subfolders is part of the hash a permission grant is stored under, so
  adding or editing a module asks for the permissions again, as editing the
  extension itself does.
- **Imports are relative** (`./` or `../`), resolved from the importing file,
  and must stay inside the plugin folder. Bare names (`import x from "lodash"`)
  are rejected with an error that says so. A specifier without an extension
  (`./lib/format`) falls back to the `.js` twin, which is what plain `tsc`
  output needs.
- **`"trndi"` is a built-in module.** Its default export is the `Trndi`
  object and it re-exports `api`, `permissions`, `data`, `net`, `storage`,
  `on` and `off`, so a module can import the API instead of reaching for the
  global. The global `Trndi` still exists.
- **Exported functions become callbacks.** Every exported function is
  published as a global unless a global of that name already exists, so
  `export function clockView()` (or `updateCallback`, `dotClicked`, ...)
  works like a top-level declaration in a classic script. Functions that are
  not exported stay private to the module. `Trndi.on(...)` works as usual.
- **Top-level `await` is native** in modules — no re-evaluation step. A
  rejection escaping it is reported as an unhandled promise rejection.
- The manifest comment still has to be the first thing in the entry file;
  imported modules need no manifest. All of the extension's files share one
  identity, one set of permissions and one context.

Detection is line based: the file is a module when a line starts with
`import ...` (not `import(` or `import.meta`) or `export ...` outside of
comments. Files that only use dynamic `import()` remain classic scripts —
dynamic import works there too, with the same resolution rules.

# Runtime limits
To keep a buggy extension from freezing or exhausting Trndi, the engine
enforces two guards:

- A script (or callback) that executes continuously for more than **10
  seconds** is aborted with an uncatchable `InterruptError`. Time spent
  waiting — on `await`, timers, or a dialog you opened — does not count;
  only busy loops do.
- JavaScript heap use across all loaded extensions is capped at **64 MB**;
  allocations beyond that fail with an out-of-memory error.

# Permissions
Each extension now runs in its own isolated JavaScript context with only the
functions it has permission to use. Permissions are coarse groups; some are
granted automatically, others must be declared in the header and approved by
the user the first time the extension is loaded.

## Baseline (always granted, no prompt)
- **`data`** — read glucose data and app info (`getReading`, `getCurrentReading`, `getLimits`, `getStatistics`, `getBasalRate`, `getUnit`, `getLocale`, `getBuild`, `getCurrentAPI`, `getCurrentUser`, `getCurrentNickname`, `predictReadings`)
- **`ui`**  — dialogs and visual changes (`alert`, `confirm`, `prompt`, `select`, `log`, `console.*`, `htmlMsg`, `htmlDlg`, `htmlYesNo`, `attention`, `notify`, `playSound`, `sayText`, `setBadgeSize`, `setDotSize`, `setDotAdjust`, `setLevelColor`, `setClockInterval`, `uxProp`)
- **`timers`** — schedule callbacks (`setTimeout`, `setInterval`, `clearTimeout`, `clearInterval`)

## Promptable (must be declared; user approves on first load)
- **`net`**      — make network requests (`Trndi.net.fetch`)
- **`exec`**     — run external programs (`runCMD`)
- **`settings`** — read/write Trndi settings and CGM thresholds (`getSetting`, `setSetting`, `setLimits`, `setTimeAndRange`, `setOverrideThresholdMinutes`)

## Declaring permissions
Add an `@perms` line inside the header comment block, listing the promptable
groups your extension needs — `net`, `exec` and `settings`. The baseline names
(`data`, `ui`, `timers`) are also accepted, but listing them has no effect
since those groups are always granted. Any other name makes the manifest
invalid and the extension will not load:

```javascript
/*
@name My Extension
@copyright (c) My Name
@perms net, exec
*/
```

On the next start, Trndi will show a dialog naming the extension and the
requested groups; click **Yes** to allow it to load, **No** to skip it for this
session. The decision is stored alongside the file's SHA-256 — if the file is
edited later, you'll be prompted again.

## When `@perms` leaves something out
Trndi reads the code as it loads it and tells you when it uses what its
`@perms` does not ask for: `Trndi.net` (or `net` imported from `"trndi"`)
without `net`, `runCMD` without `exec`, and `Trndi.storage`, `getSetting`,
`setSetting`, `setLimits`, `setTimeAndRange` or `setOverrideThresholdMinutes`
without `settings`. It says so once for each version of the file, the
Extensions page in the settings keeps showing it, and the error the code then
runs into ends in a hint such as `, perhaps as runCMD needs exec, which its
@perms leaves out`. Code that checks first is left alone: `typeof Trndi.net`,
`Trndi.net?.`, `Trndi.permissions.has("net")` or
`Trndi.api.capabilities.network` anywhere in the file. The check reads the
text, so a use in a comment or a string counts too.

An unhandled promise rejection names the extension it came from in its
dialog's title.

## Migrating older extensions
Extensions written before per-extension permissions need an `@perms` line if
they use any promptable function. Without it the function will not be defined
in the script's context and you'll see `ReferenceError: fetch is not
defined` (or similar) at runtime. Add the matching group to `@perms`, reload,
and approve at the prompt.