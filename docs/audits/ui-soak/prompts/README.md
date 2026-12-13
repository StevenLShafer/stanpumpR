# The audit prompts, redacted

The prompt each auditor is given lives in that auditor's own Google Drive
folder, because that is where the auditors read and write. These are the
committed copies, so that a later session can see what each round actually
asked for without reaching into Drive — `../README.md` says the cycle will
outlive any one session's context, and the prompts are half of the record.

**Two placeholders stand in for things that must not be in a public
repository:**

| Placeholder | What the Drive copy holds |
|---|---|
| `__SOAK_LINK__` | the soak's address with its private-link token |
| `__FOLDER_URL__` | that auditor's own Drive folder address |

The token is a bearer capability: anyone holding it can use the app
anonymously, and the Single Paper Review tab spends the operator's Anthropic
key against a cap of 200 reviews a month. `../README.md` states the rule — a
redacted copy of a prompt may be committed; the link may not.

Rounds 1 and 2's prompts were not committed; they are in the Drive folders
only. Round 3's are here because the round-2 assessment leans on them.

## What each round's prompts are built from

Each is written from **that auditor's own report** of the round before: its own
findings with what reproduced and what did not, its own list of what it could
not reach, and the neighbours of that round's fixes. They are deliberately not
one template with the names changed — the three auditors have different
instruments, different blind spots and different unreached lists, and a shared
prompt wastes all three.

What they do share, and must: the build check that stops the round if the soak
is serving the previous build, the known-and-settled list, the rule that a
finding needs a screen-level anchor, and the rule that nothing outside the
auditor's own folder may be written.
