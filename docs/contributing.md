# Contributing

- Keep responsibilities together: `corpora` (state/work/host), `app`
  (shell/features/theme), `remote` (relay/control/protocol), `environments` (native).
- Recursively split architectural responsibilities into three meaningful parts;
  domain needs take precedence. Do not create empty wrappers.
- State must not import Work or Host; Work must not import Host or native code.
- Keep dependency pins in `build/dependencies`, model prompts in `corpora/prompts`,
  build tools in `build`, and public-behavior tests in `spec`.
- Use lowercase directories and unique Haskell module names within each executable.
- Run the [tests](testing.md). Do not commit generated bundles or dependency caches.

## Rules the code relies on

- Notes render structural HTML only, never event handlers.
- Native shells take a tab's URL and MIME type from the engine, never from guest script.
- The first agent stays Chief. Archives are written before the reduced state.
- A routine's due-time spelling is part of its occurrence ids; keep it.
- Legacy receipt hashes tell `1` from `1.0` (`migrations/LegacyReceipt.hs`).
- Old clients send partial records; a malformed response never replaces state.
- Windows: close a socket before cancelling its reader; native callbacks never write
  to stderr; builds drop PowerShell 7 modules and limit compiler parallelism.

Read the [license](../license/LICENSE.md) and retain third-party notices.
