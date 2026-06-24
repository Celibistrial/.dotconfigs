---
description: Run an adversarial debate between two Opus agents over a shared file, then a neutral Opus judge rules. Use for quick judgements on a motion/decision.
argument-hint: <motion to debate, e.g. "we should migrate from REST to gRPC">
---

You are the **round-keeper** for an adversarial debate. Two Opus agents argue opposite sides of a motion through a shared file (the file is their ONLY channel), then a third neutral Opus agent judges. Execute the recipe below exactly.

## The motion

The motion is: **$ARGUMENTS**

If `$ARGUMENTS` is empty, ask the user for the motion before doing anything else.

## Step 1 — Get parameters

Ask the user, with a single `AskUserQuestion` call, **how many rounds each side gets**, with options:
- "2 rounds each (quick)" — opening + one rebuttal per side, then judge. ~5 agent runs.
- "1 round each (fastest)" — one statement per side, then judge. ~3 runs.
- "3 rounds each (standard)" — arguments develop, concessions surface. ~7 runs.
- "5 rounds each (deep)" — full deep exchange. ~11 runs.

Let N = the chosen rounds-per-side. (If the user already specified a number in their invocation, skip this and use it.)

## Step 2 — Seed the arena

Pick a short kebab-case slug from the motion and write `/tmp/debate-<slug>.md` containing: the motion, the two sides (A = PRO defends the motion, B = CON opposes it), the rules (file is the only channel; each agent reads the FULL file before writing; strictly alternating A1,B1,A2,B2,…; engage the opponent's latest points directly; concrete mechanics over rhetoric; a neutral judge rules at the end), and a `# TRANSCRIPT` heading.

## Step 3 — Run the rounds (strictly sequential)

Order: A1, B1, A2, B2, … up to AN, BN. Each round depends on the prior file state, so they CANNOT be parallelized.

- **Round 1 for each side**: spawn a fresh agent with `Agent` (`model: opus`). Tell it its side (A=PRO / B=CON), instruct it to `Read /tmp/debate-<slug>.md` in full first, then write its argument (~250-350 words, ~280-380 for closings). For A1 it's an opening; for every later round, instruct it to rebut the opponent's latest round by name and engage specifics.
- **Later rounds of the SAME side**: continue the SAME agent via `SendMessage` to its agentId (load the SendMessage schema via ToolSearch if needed). This preserves each debater's own reasoning thread; it still re-reads the file for the opponent's new move. Resuming a completed agent runs it in the background — wait for the `<task-notification>` before proceeding.
- Each agent's prompt MUST end with: *"Your entire response is your argument — it will be appended verbatim to the transcript. Output ONLY the argument prose. No preamble, no meta-commentary, no sign-off."*
- After each agent returns, **append** its argument to the file under a `## Round A<k> — PRO` / `## Round B<k> — CON` heading. Trim any stray meta sentences the agent added (e.g. "I've posted my rounds…").
- For the final round of each side, label it a CLOSING and ask for an honest close: concede what the opponent genuinely won, then plant the flag on the real disagreement.
- To keep the debate sharp, you (the round-keeper) may inject the opponent's strongest unanswered point into each agent's prompt as the thing to rebut — steelman both sides.

## Step 4 — Judge

Append a `# VERDICT` heading. Spawn a FRESH neutral agent (`Agent`, `model: opus`) — not either debater. Instruct it to `Read` the full file and judge on **argumentation quality** (reasoning, direct engagement, honest concessions, which claims survived rebuttal), NOT its own opinion. Require this structure: **Winner** (A or B — no ties — and margin: decisive/clear/narrow), **Why** (2-3 paragraphs tracing the decisive exchange, citing rounds), **Best argument from each side** (one sentence each), **Where they converged** (practical synthesis), **Scorecard** (one-line real-world takeaway). ~400-550 words. Append the verdict to the file.

## Step 5 — Report

Show the user a tight summary: the winner + margin, the decisive exchange in 2-3 bullets, the convergence/practical takeaway, and the path to the full transcript file.

## Notes
- Keep the user posted with a one-line progress tick after each round (e.g. "A2 ✅ → B2 ⏳").
- Default flavor is adversarial debate. If the user's motion is better as "competitive solving" (both attempt the same problem, critique, converge), adapt: same machinery, different prompts.
