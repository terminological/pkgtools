# Evidence and uncertainty in source analysis

Status — superseded by [the three-extractor specification](analysis-extractors.md).
Retained as background; scoring and pronoun automation are not active work.

Date — 2026-11-30

## Problem and intended behaviour

The analyser needs to distinguish functions, column references, and ordinary
values without turning incomplete static evidence into a confident assertion.
Namespace qualification and `.data$` insertion both change lookup behaviour.
False positives in either transformation are costly, so abstaining is a useful
outcome. Detection should be broader than automatic editing.

The current failure is concrete: in `fix_unqualified_fns_bulk()`, `path` and
`matches` refer to columns, but their names also match exported functions.
`function_evidence = "package_export"` currently records that a matching export
exists, not that this occurrence resolves to it. The resulting function
classification hides the competing explanation. See the
[active issue](active-issues.md#export-name-candidates-can-mistake-data-mask-and-selection-columns-for-functions).

The user reports that the existing `.qualify_with_parse_data()` is reasonably
reliable for calls but misses function values passed as arguments. Inspection
confirms that its current caller sets `references = FALSE`, selecting
`SYMBOL_FUNCTION_CALL` tokens. Its optional reference mode also selects generic
`SYMBOL` tokens; enabling that mode alone would introduce the same ambiguity.
This is a baseline to compare against, rather than a reason to classify all
argument values whose names match exports as functions.

The user's working prior is that external functions passed as values are
uncommon, with distribution parameters such as `rnorm` a typical example.
Treat that as a hypothesis for calibration on representative projects, not a
measured frequency or a permanent list of approved callback names.

## Separate the questions

For each symbol occurrence, distinguish:

1. **Syntactic role:** callee, argument value, formal default, selection operand,
   formula term, assignment target, quoted name, or member component.
2. **Evaluation context:** ordinary evaluation, data mask, tidy selection,
   formula DSL, formula lambda, quoted/defused code, or unknown context.
3. **Likely value role:** callable function, column reference, ordinary
   environment value, or unresolved alternatives.
4. **Binding/provider:** local or enclosing binding, package definition,
   imported binding, candidate namespace exports, or unresolved lookup.
5. **Permitted action:** no change, review a namespace proposal, automatically
   qualify, review a pronoun proposal, or automatically add a pronoun.

These questions cannot be collapsed into one category. A function can be
called inside a data-mask expression. A callback argument can be evaluated
inside a surrounding mask. An ordinary value can be passed to a masking
function through a non-masking argument. Identifying a masking function does
not establish how every one of its arguments is evaluated.

Also distinguish data masking from tidy selection and other formula languages.
Tidyselect has its own variable and helper syntax; identifying a selection
column does not justify inserting `.data$`. See the
[tidyselect selection language](https://tidyselect.r-lib.org/reference/language.html).
A formula may describe model variables, store an unevaluated expression, or
represent a callback lambda. For example, rlang can convert `~ .x + 2` to a
function. See [rlang formula conversion](https://rlang.r-lib.org/reference/as_function.html).
Formula syntax alone does not establish column lookup or pronoun support.

## Evidence sources and limitations

| Signal | What it supports | Why it is insufficient alone |
| --- | --- | --- |
| Symbol in callee position, `f(x)` | Function-call intent | The runtime binding and intended namespace may still be unknown; evaluation can be captured by a DSL. |
| Nearest lexical function definition | Locally resolved callable value | Static analysis remains approximate about reassignment and execution order. |
| Parameter or other local binding | Local resolution; avoid external qualification | Does not establish whether the value is a function, column-name string, or another object. |
| Matching exported function name | A possible function provider | Arbitrary columns and values can have the same name. |
| Argument explicitly documented or inferred as a callback | Function-value intent | Needs reliable callee resolution and argument matching; documentation may be incomplete. |
| Default such as `rng = rnorm`, later invoked as `rng(...)` | Function-value intent supported by local use | Forwarding and reassignment can weaken the inference; `rng` itself is locally resolved. |
| Documented data-mask or selection argument | Special evaluation context for that argument | May depend on method dispatch, forwarding, or version; does not identify individual columns. |
| Expression capture and evaluation in a function body | Possible nonstandard evaluation | Capturing expressions is used for several purposes and does not prove data masking. |
| Known wrapper forwarding an argument into a masking function | Inherited argument behaviour | Requires tracking which argument is forwarded and how it is transformed. |
| Data-frame-like input from a constructor, pipeline, or supplied schema | Possible tabular input and column names | Static type/schema inference can be incomplete or invalidated by later transformations. |
| Unmatched argument routed into `...` | Possible expression capture or column creation | Ordinary forwarding, lists, formatting options, and misspellings also use `...`. |
| Formula syntax | Possible DSL or delayed evaluation | Models and formula lambdas have different semantics; `.data` may not be available. |
| Existing `.data`, `.env`, `{{ }}`, or injection | Explicit syntax and nearby evaluation evidence | Evidence applies to its expression and evaluation boundary, not indiscriminately to the whole call. |

### The data-frame and formals heuristic

The proposed heuristic is worth testing: a call with likely tabular input and
arguments outside its ordinary formals may be capturing expressions. However,
keep three distinct observations: the argument's label, the expression supplied
as its value, and the formal parameter to which it matches. A symbol appearing
as an argument value is not an unmatched formal merely because its spelling
differs from the formal's name.

Argument matching must account for exact names, partial names where permitted,
positional arguments, `...`, and pipe-inserted arguments. If matching depends on
unknown dispatch or dynamic dots, record uncertainty. These are language rules,
not mask detection. See [R argument matching](https://stat.ethz.ch/R-manual/R-devel/doc/manual/R-lang.html#Argument-matching).

Even after matching, neither tabular input nor unmatched dots proves a mask.
`list(new_column = value)` can simply construct a list. Conversely, a named
formal such as `cols` may implement selection, and a function can receive its
data indirectly. Tabular-input inference should therefore contribute evidence,
without being a required gate or granting permission for `.data` edits.

Static analysis can sometimes infer tabular origin and schema from constructors,
literal data, or user-supplied declarations. It cannot generally establish
runtime classes or complete column names. Keep inferred facts, assumptions,
and unknowns separate; never execute target code to discover them.

## Options for acquiring context

| Option | Advantages | Limits and risks |
| --- | --- | --- |
| Expand the current function-name list | Quick improvement for familiar APIs | Cannot cover new frameworks, wrappers, or argument-specific semantics; spelling can resolve to another function. |
| Generic syntax/formals heuristics | Works for previously unseen APIs; cheap on a single file | Weak evidence; many ordinary functions and DSLs look similar. |
| Read installed signatures and structured documentation | Can identify argument contracts without executing target code | Documentation conventions vary, methods may differ, and installed versions may differ from the project. |
| Inspect function and wrapper bodies statically | Can discover callback invocation, capture, forwarding, and evaluation patterns | Requires bounded interprocedural analysis; dynamic dispatch and metaprogramming remain uncertain. |
| Infer tabular origin and column flow | Helps distinguish columns, callbacks, and environment values | Schema may be partial, transformed, or dynamic; branch-sensitive inference is substantial work. |
| Accept explicit project/framework declarations | Supports new APIs and user knowledge immediately | Requires maintenance and provenance; declarations can become stale. |
| Calibrate a statistical model on labelled cases | Could combine signals into comparable probabilities | Needs representative labels, held-out evaluation, and ongoing calibration; current fixtures alone are insufficient. |

Recommended direction for review: combine generic heuristics, versioned
argument contracts, and explicit overrides, then add bounded source inspection
and schema inference where they materially improve decisions. Keep a small
set of well-understood contracts as evidence, not an exhaustive whitelist or
the only route to recognising a special evaluation context.

A contract should identify the resolved callee, applicable version/method,
argument, evaluation mode, forwarding behaviour, and whether `.data` is
supported there. Record whether it came from supplied configuration,
documentation, or static body analysis. Wrapper inference matters because
forwarding can inherit masking behaviour, as described in
[rlang's programming patterns](https://rlang.r-lib.org/reference/topic-data-mask-programming.html).

All optional context acquisition remains on demand. A single-file analysis can
return useful but less certain results; project scanning is not a prerequisite.
Missing dependencies, unavailable documentation, or unresolved methods lower
confidence rather than triggering installation or execution of the project.

## Strength of evidence: alternatives

**Option A — ordinal evidence levels.** Use `none`, `weak`, `moderate`,
`strong`, and `established` for a particular claim, retaining supporting and
contradicting observations. These labels describe evidence, not percentages.
`established` applies only to the stated claim: callee syntax establishes call
intent, for example, without establishing its runtime provider.

**Option B — weighted scores.** Combine explicitly documented features into
separate function, column, and ordinary-value support scores. This makes
ranking possible but requires care with correlated evidence: the same export
appearing through several re-exports is one observation, not several votes.
Uncalibrated totals must not be displayed as probabilities.

**Option C — calibrated probabilities.** Estimate competing value roles from
labelled examples and report uncertainty. This best matches a balance-of-
probabilities interpretation, but only after defining the prediction target,
sampling representative projects, and testing calibration on held-out data.
Context and value-role probabilities would be separate: a symbol can denote
a function within a mask. An unresolved result is not evidence for “neither”.

Proposal: start with option A and retain the raw evidence needed to evaluate B
or C later. Give each occurrence support for function value, column value, and
ordinary environment value independently, plus an explicit unresolved state.
Do not force these support levels to sum to one. If calibrated probabilities
are later added, define mutually exclusive value-role hypotheses and include
an unknown/other outcome before requiring their probabilities to sum to one.

The initial prior for an arbitrary bare argument value should favour an
ordinary value or uncertainty over a function solely because its name matches
an export. A recognised callback formal, local invocation of that formal, or
other independent evidence can raise function support. Do not generalise that
prior to actual call positions, where the syntax supplies much stronger intent.

## Proposed finding representation

Retain source ranges, nodes, block identity, and existing syntactic roles. Add
an evidence record, either as a linked table or a structured list column:

| Field | Proposed content |
| --- | --- |
| `context_candidates` | Evaluation modes, per-mode support, and applicable argument/expression boundary. |
| `value_support` | Function, column, and ordinary-value support, with an unresolved/competing-evidence status. |
| `binding_origin` | Local/enclosing, package, import, external candidate, or unresolved. |
| `provider_candidates` | Possible namespaces and evidence of actual binding, distinct from name matches. |
| `evidence` | Stable reason codes, provenance, source locations, and assumptions. |
| `contradictions` | Evidence against each proposed interpretation. |
| `context_completeness` | Which package files, declarations, signatures, schemas, and method/version information were available. |
| `decision` | Leave, review, or automate, separately for namespace and pronoun changes. |
| `decision_reason` | The applicable policy and any unmet requirements. |

Possible reason codes include `callee_syntax`, `export_name_match`,
`lexical_binding`, `callback_formal_contract`, `formal_invoked_in_body`,
`selection_argument_contract`, `capture_forwarding`, `tabular_origin_inferred`,
`column_in_supplied_schema`, and `formula_semantics_unknown`. Names are
provisional; the requirement is to explain each conclusion reproducibly.

Replace the overbroad meaning of `package_export` with two distinguishable
observations: an export-name candidate and evidence that an occurrence denotes
that exported function. Preserve compatibility through an explicit schema
decision rather than silently changing the meaning of an existing column.

The output must retain uncertain occurrences even if they are not in a
high-confidence function view. Options are a shared symbol-occurrence table
with typed views, or the existing tables linked to a common evidence table.
Filters for editing should use the decision policy; discovery views can include
weak candidates without calling them confirmed functions. Resolve whether the
existing `filter_unqualified_functions()` becomes that policy-aware view or
remains a syntactic filter with a separate proposal helper.

## Automation policy is a separate decision

The highest-scoring interpretation need not be safe enough to edit. Start
with explicit evidence gates; choose numeric thresholds only after validation.

| Situation | Namespace action | Pronoun action |
| --- | --- | --- |
| Locally resolved binding | Always leave; already resolves locally | No automatic edit based on local binding alone. |
| Actual external call with established provider and understood evaluation | Candidate for automation | None based on the call identity alone. |
| Bare value with only an export-name match | Retain ambiguity; do not automatically qualify | Do not automatically add `.data`. |
| Callback-value intent strongly supported, provider established, no competing column interpretation | Candidate for automation after callback fixtures pass | None. |
| Probable column in an unknown masking/selection/formula context | No automatic namespace edit | Review only; pronoun semantics are unestablished. |
| Established column lookup in a `.data`-supporting data-mask argument | No namespace edit to that symbol | Candidate for automation only with sufficient column-vs-environment evidence. |
| Tidy selection, unsupported formula DSL, injection, or competing strong evidence | Require context-specific policy or abstain | No generic `.data` rewrite. |

Provider selection needs its own confidence: a strong function interpretation
does not choose between competing packages. User package preferences can guide
review, but must not manufacture evidence that a bare column is a function.
Even syntactic calls inside a DSL may need review if qualification would change
the expression that the consumer inspects.

## Cases that the specification must distinguish

| Example | Required interpretation or uncertainty |
| --- | --- |
| `dplyr::select(data, matches)` | Bare selection symbol; matching a function export is insufficient for qualification. |
| `dplyr::select(data, matches("^x"))` | Helper call, distinct from a bare column; provider/context still assessed separately. |
| `dplyr::mutate(data, y = purrr::map(path, ~ readr::read_lines(.x)))` | `path` may be a mask column despite being passed to an ordinary nested function; `.x` belongs to the lambda. |
| `tidyr::unnest(data, matches)` | Selection evidence for a column, rather than a function-value assumption. |
| `simulate(n, rng = rnorm)` where `rng` is invoked locally | Callback evidence for `rnorm`; resolve provider separately and leave local `rng` uses alone. |
| `unknown_api(data, matches)` | Competing ordinary value, column, and callback explanations remain visible. |
| `custom_wrapper(data, new = amount + offset)` forwarding into a mask | Infer per-argument context where supported; distinguish column and environment evidence. |
| `model(y ~ treatment, data = data)` | Formula/data relationship is evidence; `.data` support is not implied. |
| `purrr::map(x, ~ rnorm(.x))` | Formula lambda containing an actual function call; do not ignore its body as generic quoted code. |
| `list(path = rnorm)` | Argument label and value have different roles; export-name evidence alone is not a callback contract. |

## Phased specification and validation

- [ ] Agree the evidence axes, unknown state, and ordinal labels; decide how
  evidence and automation decisions appear alongside existing tables.
- [ ] Label representative fixtures by occurrence, allowing multiple plausible
  interpretations and explicitly requiring abstention in ambiguous cases.
- [ ] Add the observed `path`/`matches` cases, distribution callbacks, local
  shadowing, selections, formulas, custom wrappers, dynamic dots, and valid
  controls with colliding export/column names. Keep corrected outputs separate
  for namespace and pronoun policies.
- [ ] Prototype generic argument/context analysis and a small argument-contract
  interface in `design/prototype`, including provenance and unknown results.
- [ ] Write intended-behaviour tests and demonstrate failures before production
  changes. Compare actual-call coverage with `.qualify_with_parse_data()`.
- [ ] Implement evidence collection without automatic rewriting; review its
  explanations and disagreements on package and analysis-project fixtures.
- [ ] Measure namespace and pronoun proposal precision separately, along with
  recall, abstention/coverage, and provider-resolution errors. Use held-out
  projects to avoid tuning solely to this repository's cases.
- [ ] Agree acceptable false-positive rates and minimum evaluation sample sizes
  before enabling automation for additional reference categories. If using
  probabilities, evaluate calibration rather than accuracy alone.
- [ ] Integrate agreed decisions with the change-set infrastructure, previews,
  fresh parsing, stale-source checks, and no-op/idempotency tests.

Review these options before implementation, retaining uncertain callbacks and
column candidates with their competing evidence. This document refines phases
1, 3, 4, and 5 of the [Tree-sitter roadmap](treesitter-plan.md).
