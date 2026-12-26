# How to defend a change

Bring a diff, one input and your prediction. The goal is to tell whether you could recognize a plausible wrong implementation, including one that passes every supplied test.

## Office hours

Ask by exercise ID. “0B: why does the slope double? Hint only.” “4C: challenge my buffer lifetime argument.” Include the smallest failing input, the result you expected and the first thing that surprised you. For a local change, paste the relevant excerpt or share a pushed branch and commit. A local editor buffer is invisible to the instructor.

If a question exposes a missing prerequisite, ask to **patch the book at that ID**. Add the smallest worked example that closes the gap before the exercise. Preserve the ID, so notes and bookmarks still work. If the old wording admits two implementations, add a distinguishing case to the checks. A personal detour can stay in notes. The next question always starts at the same exercise.

## Review a whole chapter

Use this short record in a notebook or commit description. Keep predictions separate from observations so you can see what changed your mind.

```text
Chapter and revision:
One invariant and the code that enforces it:
Smallest input that would break a plausible alternative:
Prediction / observation / reproduction command:
Decision I rejected and what would reverse it:
LLM contributions I kept, changed or discarded:
One deletion I tried and the result:
Open question / next ID:
```

Ask for a defense. Expect one question at a time. First trace your own program without running it. Next change one assumption: a shared node, a singleton axis, a tail tile or a second optimizer step. Finally defend where the rule lives. Why must every backend agree? Which layer could disappear? The instructor should challenge the weakest claim first, let you answer, then ask for evidence.

## Audit the slop rate

Before reading a generated explanation, list the **new decisions** in the diff: a representation, helper, dependency, pass, cache, exception or test that adds a distinct maintenance obligation. Include handwritten decisions. For each, name its present caller, the failure or cost it prevents and the simplest alternative. Delete or merge something in a scratch diff, then rerun the relevant check or measurement.

Record `unsupported decisions / decisions reviewed`, with names and reasons. Count a decision as unsupported if after review you cannot justify its presence or explain its behavior. A review of zero decisions is unscored. This is a discussion aid, not a target or an estimate of AI authorship. Splitting one helper into ten doesn't earn credit.

Example: a patch introduces a shape verifier, a second backend-specific verifier, a schedule cache and an index printer. A malformed graph demonstrates the first; the printer isolates a wrong offset. Both verifiers enforce the same condition, and you compile only once. Start at 2/4. Remove the duplicate and cache, rerun the counterexample, and record whether compile time or behavior changed. If the backend really requires stricter alignment, explain why that check belongs there instead.

## When to advance

| Evidence | Ready | Revisit |
| --- | --- | --- |
| Semantics | Predicts a new trace and explains the result | Recites the reference output |
| Architecture | Locates an invariant and defends its owner | Adds a special case for each consumer |
| Experiment | Reproduces a result with a negative control | Reports a single loss or timing |
| Ownership | Explains unfamiliar code and justifies each retained decision | Relies on an LLM's rationale without testing it |

A wrong prediction followed by a convincing diagnosis counts. An unexplained correct result doesn't. You can self-review with the same rubric offline. Close the chapter when the checks, integration experiment and defense agree. Record any missing hardware result as **unmeasured**.
