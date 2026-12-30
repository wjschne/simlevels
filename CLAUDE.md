# simlevels

R package that simulates multilevel data from path models written in lavaan
syntax, with any number of nested levels.

## Conventions

Read `dev/CONVENTIONS.md` before adding or changing a function. Rules not
given there follow `../simstandard/dev/CONVENTIONS.md`.

- Refer to rules by ID (e.g., MOD-2) in commit messages when relevant.
- When a decision sets or changes a convention, update `dev/CONVENTIONS.md`
  in the same commit.
- If a request conflicts with a rule, point out the rule and ask before
  breaking it.

## Other project files

- `dev/ARCHITECTURE.md`: how model text becomes data.
- `dev/priorities.md`: decisions, roadmap, and backlog.
- `dev/examples.md`: worked examples, written before the code.
- `dev/prototype/`: the two-level prototype that the package replaces.
