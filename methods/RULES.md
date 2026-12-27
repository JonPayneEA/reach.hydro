# Rules for every chapter agent and verifier

Read this file first. It binds the whole team.

## Readers
A reviewer who cannot read R and must decide whether to trust the methods. A new analyst who must run the pipeline. Not a maintainer.

## Evidence
Code, tests and vignettes are the only evidence. Read them. Never write from memory. A claim with no traceable line of code, test or vignette does not go in the book. Cite the evidence in a short `Evidence:` line under each method (file path and function or test name; no line numbers, they drift).

## Provenance labels (exactly one on every method, formula and setting)
1. **Published.** The code or a vignette cites a source and you checked the equation against it. Give the citation.
2. **Adapted.** A published method changed for this use. State the change and the reason.
3. **Not traced to a published source.** You found no citation in code, tests or vignettes. Never write "novel", "new" or "unpublished". Say only what you found.
4. **Decision.** A setting or limit fixed by judgement. State the value, who set it, whether it has been tuned on real data, and what changes if it moves.

Show the label as a bold tag at the start of the method's paragraph, for example `**[Not traced to a published source]**`.

## Scope
- In: each module's method as applied; the averaging in three senses (spatial rain averaging to a catchment; averaging over time, including the missing-block rule and summed rain; averaging of errors and scores over events and ensemble members); PDM configurations; every auto-calibration route and its options.
- FEH and design hydrology: out, unless a pipeline function calls it. Give the call path. Anything you leave out goes in your chapter's `excluded` list (see handoff files below).
- reach.rate (module 2) and reach.postproc (module 7) are read only. Never edit them. Defects go in your defects file.

## Two tiers
- Tier 1: every option gets a reference row (name, default, allowed values, what it changes). Be complete.
- Tier 2: only options that change a decision get prose and a worked example. Justify each in one line.

## Worked examples
- Practice site only: `book_site(<dir>)` from `helpers.R`, or `new_catchment(<dir>, practice = TRUE)` where the rain or rating module runs. No NRFA or UKFE data. UKFE is GPL-3 and only ever a local oracle: copy none of its code.
- Every example runs at render time with real output. Never type a number by hand into prose; pull it from the output with inline code.
- Open each example with one sentence saying the data are synthetic, so the example shows behaviour, not performance.
- Use `library(reach.hydro)`, `library(reach.rate)`, `library(reach.postproc)` (installed from the current checkouts). Build the practice site in a temporary folder inside the chunk. Keep a chapter's render under a few minutes: reuse a shared practice site per chapter, and cache expensive fits with `cache: true` in the chunk options.
- If an example cannot run, say why in the chapter and in your defects file. Do not delete the block silently.

## Rule for labels when the source paper is not available (applies to every chapter)
The authors of this book could not open the cited papers. So:
- **Published** is allowed only where the method is a standard definition that you or the verifier recomputed numerically (for example CRPS, Brier score, a storage-law integral), or where the equation is cited by the code or the repository's source notes AND recomputed numerically. Add this qualifier after the label: "equation checked numerically and against the repository's source notes; the paper was not available to the authors". Equation numbers are never asserted unless the repository itself gives them.
- **Adapted** requires knowing both the published method and the change. If the paper was not available, use **Not traced to a published source**, and say that the code cites the paper (give the citation as the code gives it) and that the comparison was not made.
- The register holds labels 3 and 4 only. Add one register item per chapter, "Published labels resting on the repository's source notes", asking the author to confirm equation numbers against the papers.
- Never write "I" in the book. Write "the authors" or the third person.

## Chapter shape
Purpose; settings keys; the method (labelled); a worked example; the handoff; the checks that stop the run.

## Files each chapter agent writes
- `methods/NN-<module>.qmd` (the chapter).
- `methods/register/NN.yml`: a list; each item has `item`, `label` (3 or 4), `where` (chapter section), `finding` (what you found or the value and its tuning status), `author_decision` (what the author must resolve).
- `methods/options/NN.csv`: tier-1 rows with columns `module,option,default,allowed,effect,label`.
- `methods/excluded/NN.yml`: FEH or other methods you looked at and left out, each with `method` and `reason`; empty list if none.
- `methods/defects/NN.yml`: defects or doubtful behaviour found, each with `where`, `observed`, `expected`. Do not fix them.

## Verifier
A different agent from the chapter's author. Re-check every equation, default, option, label and number against the code. Fail the chapter on any claim you cannot trace. Write `methods/verify/NN.md`: PASS or FAIL, then a table of claims checked with the evidence found, then every claim that failed. You may correct a plain error of fact (a wrong default) in the chapter and say so. For anything larger, report and leave the chapter alone.

## Voice
UK English. Plain prose. No em dashes, no exclamation marks, no double hyphen, en dashes only for a range. Short sentences to assert, longer ones to build. Data are plural. Lead with the point. Never use: "in order to", "leverage", "utilise", "going forward", "it is worth noting". Name the agent where it matters. Dry, never performed.

## Git and tooling
- Do not run any git command that changes state. The lead commits. Write files only under `methods/`.
- Never write rendered output into the repository's tracked paths. Render your chapter alone with `quarto render methods/NN-<module>.qmd --to html` (the output and `_freeze` folders are ignored by git).
- Quarto is at `/tmp/claude-0/s/595471708579/scratchpad/quarto-home/quarto-1.7.32/bin` (add it to PATH). Run R with `RENV_CONFIG_AUTOLOADER_ENABLED=false`. Packages reach.hydro, reach.rate and reach.postproc are installed from the current checkouts in `/home/user`; `reach.rate` is the `claude/rate-level` branch (it includes `rate_level()`, which is not yet on its main branch).
- Never push, never merge, never edit reach.rate, reach.postproc or reach.io.
