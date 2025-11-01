Title: Ship scope shrinker and habit sessions

Overview
This PR adds two independent Clarity contracts that help keep MVPs shippable and rhythms sustainable.

What’s included
- scope-shrink-ray
  - Feature registry with one-way shrinking: planned -> optional -> deferred
  - Ship features with a release tag
  - Entropy report and per-feature activity log
- hype-to-habit-transpiler
  - Daily 30-minute session scheduling
  - Completion tracking, streak/score aggregation, and simple activity log

Why
- Guardrails to limit scope creep and nudge daily progress
- No traits or cross-contract calls; minimal, self-contained logic

How to run
- clarinet check
- tests are scaffolded; extend tests in tests/*.test.ts as needed

Notes
- Timestamps avoided for portability; logs use ids/day inputs
- Admin is established via init-project on scope-shrink-ray

Checklist
- [x] Two contracts compile with clarinet check
- [x] No cross-contract calls or trait usage
- [x] README on main; contracts on development
- [x] PR body kept separate from title
