# Oracle as rule source of truth

**Status:** accepted

Match quirks, deck makeup, AFK windows, and golden sequences are checked against the bundled JS monolith at `reference/oracle.html`. The Elm Domain is the runtime rules engine for this branch, but when parity is unclear the oracle wins until deliberately documented otherwise. Keeping one frozen reference avoids “which JS file?” drift during the rebuild.
