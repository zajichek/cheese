# cheese 1.0.0: concept discovery and ecosystem assessment

**Assessment date:** 2026-12-03 (America/Chicago)  
**Repository baseline:** `cheese` 0.1.4, commit `30c8fcffbbc65798c2f5dd264a93591d17b46fee`  
**Status:** Research and exploratory design; no 1.0.0 implementation or API decision

## Executive summary

The strongest idea in the 0.1.4 package is *preserving the identity of an input while changing its structural representation or applying a computation*. This appears in `divide()`/`fasten()` (group keys), `depths()` (location), `dish()`/`stratiply()` (input identity), and `descriptives()` (function and variable identity). The current package implements these ideas largely through data frames, nested lists, and table specific conventions. Its second idea, computing values separately from their presentation, appears in `absorb()` and the descriptive table pipeline.

These ideas are useful, but the assessed ecosystem covers most of the operations already. Base R supplies `split()`, `lapply()`, `rapply()`, `Map()`, `expand.grid()`, `sprintf()`, and `aggregate()`. `purrr` supplies recursive mapping and indexed mapping. `rrapply` already combines predicate controlled traversal, paths, pruning, melting, binding, and reconstruction. `collapse` supplies recursive splitting and two dimensional binding with identifiers. `glue` handles templates backed by named data. `tidyr` and `gtsummary` cover much of the rectangular and statistical presentation work. These are documented capabilities, not evidence that each package solves every edge case in the same way. [R1–R12]

**Recommendation:** Do not start a general purpose `cheese` 1.0.0 implementation yet. First determine whether a specific, recurring workflow needs *lossless, path aware, partial collapse of irregular nested R objects* and remains cumbersome after trying `rrapply` and `collapse`. If that need is demonstrated, a small base R package centered on explicit paths and user supplied combination may be defensible. If it is not, the better outcome is to keep 0.1.x as the historical package and use existing tools. A zero dependency rewrite of the legacy API would add maintenance without clear net utility.

This is a conditional recommendation, not a claim that the proposed structural operation is novel. The strongest competing implementation, `rrapply`, was assessed from its current documentation but could not be executed in this environment.

## Evidence and scope

The repository review covered the complete [function source](../../R/FUNCTIONS.R), [namespace](../../NAMESPACE), [metadata](../../DESCRIPTION), all `man/*.Rd` files, both [package vignettes](../../vignettes/cheese.Rmd), the [descriptive table vignette](../../vignettes/describe.Rmd), README, and NEWS. There is one R source file (2,288 lines), 15 exported functions plus the re-exported pipe, eight internal functions, and no `tests/` directory or other test files. The package has 12 Imports and one Suggests (`rmarkdown`). Version 0.1.4 is a maintenance baseline; backward compatibility is outside this assessment.

“Verified locally” below means the repository or an executed R example was inspected. “Documented” means the cited upstream manual was inspected; it does not imply local execution. “Proposal” means an unimplemented design hypothesis.

### Small reproducible checks performed

With R 4.6.2, the installed packages used for local examples were `purrr` 1.2.2, `dplyr` 1.2.1, `tidyr` 1.3.2, `glue` 1.8.1, and `data.table` 1.18.6.1. The following calls ran successfully without modifying the repository:

~~~r
values <- list(median = 5, q1 = 3, q3 = 7)
as.character(glue::glue_data(values, "{median} ({q1}, {q3})"))
# [1] "5 (3, 7)"
sprintf("%s (%s, %s)", values$median, values$q1, values$q3)
# [1] "5 (3, 7)"

pieces <- split(iris, iris$Species, drop = TRUE)
means <- lapply(pieces, function(d) mean(d$Sepal.Length))
data.frame(species = names(means),
           mean = unlist(means, use.names = FALSE),
           row.names = NULL)
#      species  mean
# 1     setosa 5.006
# 2 versicolor 5.936
# 3  virginica 6.588
~~~

A base R recursive walk, stopped at data frames, located a data frame at integer path `c(1L, 2L)` in a list containing an API shaped branch and a model object. A base R partial bind retained the outer list names (`north`, `south`). These checks establish feasibility for small examples, not robustness or performance. `rrapply` and `collapse` were not installed locally; their behavior below is attributed to their manuals. No representative user workflows or external users were studied.

## Legacy package: concepts and relationships

| Function(s) | Actual role in 0.1.4 | Underlying concept | Assessment |
|---|---|---|---|
| `divide()` | Repeatedly `split()`s a data frame by selected columns into named nested lists; optionally removes keys and compresses levels | Construct hierarchy with group identity | Useful idea, data frame specific implementation |
| `fasten()` | Finds a uniform data frame leaf depth, then repeatedly row binds and optionally restores list names as columns | Collapse hierarchy while carrying context | Closest to a possible general structural concept; currently assumes data frame leaves and uniform depth |
| `depths()`, `depths_string()` | Traverse lists and return matching depths or a compact signed index string | Predicate based structural discovery | Depths alone discard locations; the string is an encoding, not a directly usable path collection |
| `dish()` | Applies a two argument function to combinations of selected data frame columns, returning nested results | Structured evaluation over input combinations | Mostly mapping over a Cartesian product |
| `stratiply()` | `divide()` followed by depth aware mapping | Grouped evaluation with named result structure | Convenience composition |
| `absorb()` | Groups repeated keys, replaces regex matches in text in sequence, optionally parses and evaluates result | Separate computation from rendering | Strong motivation; current replacement and evaluation mechanism is fragile |
| `descriptives()`, `univariate_associations()` | Apply named functions to selected variables/pairs and preserve function, variable and result labels | Structured result provenance | Useful pattern, but current schema is tuned to statistical columns |
| `some_type()`, `typly()` | Match classes via `methods::is()` and map over selected columns | Predicate based dispatch | Thin wrappers over type tests and mapping |
| `muddle()` | Independently sample selected columns | Permutation for sensitivity checks | Small, domain specific convenience |
| `stretch()`, `grable()` | Widen multiple key/value columns and render multi level headers from delimited names | Presentation of hierarchical columns | Closely tied to `tidyr` and `kableExtra` |
| `univariate_table()` | Orchestrates summaries, templating, strata, association metrics, pivoting and rendering | Statistical report assembly | Large specialized application, not a general primitive |

The internal `actual_depth()` translates absolute/negative depths for `divide()` and `fasten()`. `order_levels()` serves `stretch()`. `default_univariate_functions()` and `descriptives_component()` build the `descriptives()` schema. `absorb_descriptive_variable()` and `absorb_descriptives()` connect that schema to `absorb()`. `f_add_n()` and `remove_duplicates()` support only table presentation. The functional chain is:

~~~text
divide → stratiply → mapped result → fasten
depths ───────────────────────────────┘
dish → univariate_associations ──────────────┐
some_type → typly → descriptives → absorb → univariate_table
divide/fasten → descriptives/table strata ───┤
stretch → grable → rendered table ────────────┘
~~~

The arrows show use or conceptual flow, not inheritance. The [first vignette](../../vignettes/cheese.Rmd) demonstrates split/bind, pairwise evaluation, templating, traversal, and pivot/render. The [second vignette](../../vignettes/describe.Rmd) devotes most space to tailoring the descriptive table. This supports the distinction between general structural ideas and a large statistical application.

Two implementation details matter for redesign. `fasten()` rejects leaves at multiple depths and only accepts data frame leaves. `absorb()` treats keys as regular expressions, replaces sequentially (so later keys can alter earlier replacements), and optionally uses `eval(parse(...))`. These behaviors are verified in source and [manual pages](../../man/absorb.Rd); they should not become unexamined 1.0.0 contracts.

## Ecosystem assessment

| Problem | Established solutions and verified/documented behavior | Remaining inconvenience | Novelty judgment |
|---|---|---|---|
| Walk an irregular list and select nodes by predicate | Base `rapply()` traverses terminal elements by class; `purrr::modify_tree()` has configurable node/leaf traversal; `purrr::map_depth()` supports ragged depths and a node predicate; `rrapply()` accepts a condition and can expose names, positions and parents [R1–R4] | Base `rapply()` does not return explicit, typed paths and treats list based objects according to its recursion rules; stop policies need care | General path discovery exists in `rrapply`; a new depth query alone has little value |
| Retrieve or update a known path | Base nested `[[`; `purrr::pluck()`, `pluck<-()` and `modify_in()` support deep access and updates [R3] | Repeatedly manipulating *many discovered* paths can still require bookkeeping | Not a stand alone reason for a package |
| Split a data frame and retain keys | Base `split()`, `stats::aggregate()`, `tidyr::nest()`, `collapse::rsplit()` [R5–R7] | Base split naming, missing groups, and key restoration require explicit choices | Existing solutions are adequate |
| Flatten/bind nested results with provenance | Base nested `lapply()` and `rbind()`; `purrr::list_rbind(names_to=)` for one level; `data.table::rbindlist(idcol=)`; `rrapply(how="melt"|"bind")`; `collapse::unlist2d(idcols=)` [R2, R6, R8, R9] | A *partial*, arbitrary-object-preserving collapse with explicit full paths may still be awkward; the documented tools' exact behavior for that case needs executable comparison | Narrow unresolved gap, not established novelty |
| Evaluate all combinations or grouped inputs | Base `Map()`, `mapply()`, `expand.grid()`, `split()`; `purrr::imap()`/`pmap()`; `dplyr::across()` [R5, R10] | Identities must be carried explicitly when a flat record output is desired | Usually straightforward composition |
| Preserve function/input/result identity | Named lists and records in base R; `purrr::imap()` and `list_rbind(names_to=)`; `broom` tidiers for models [R8, R10, R11] | No universal schema fits arbitrary outputs; a custom record convention is easy to write for a particular workflow | General result collection alone is not a compelling package |
| Fill a template from computed values | Base `sprintf()` and `paste()`; `glue::glue_data()` accepts a named list, environment or data frame [R12] | Repeated keys need a reduction step; type specific formatting is a domain decision | Ordinary interpolation is already well served |
| Summarize and render statistical tables | `stats::aggregate()`, `dplyr::across()`, `skimr::skim()`, `gtsummary::tbl_summary()` with statistic templates and `add_p()`; `tidyr::pivot_wider()` supports multiple key and value columns [R5, R10, R13, R14] | Specialized presentation preferences remain | Better addressed in these domain packages |

`data.tree` offers a richer mutable hierarchical object model [R15]. It is relevant when the *tree itself* is the application model; it is a poor fit as an internal dependency for a small tool operating on ordinary R lists. `rlist::list.search()` also documents recursive predicate search [R16]. Their presence reinforces that a generic “search a list” package identity would be weak.

The strongest competing package, `rrapply` 1.2.8, is especially material: its documented modes include predicate guided `prune`, path/value `melt`, `bind` and `unmelt`, and it reports no external package dependencies [R2]. `collapse` 2.1.9 documents `rsplit()`, `rapply2d()` and `unlist2d()` with identifier columns; unlike the desired hypothetical base-only package, it imports `Rcpp` [R6]. A future design must show a concrete gain against these APIs, not just a different name.

## Candidate concept evaluations and disposition

The seven criteria from the brief are applied in words below. “Conditional” means a research question remains, not an implementation commitment.

| Candidate | Net utility and generality | Simplicity, independence, composability, maintenance, coherence | Disposition |
|---|---|---|---|
| Representation from structured values (`absorb`) | Valuable in reporting and programmatic text, but `glue_data()` or `sprintf()` solves the common case. Repeated key reduction is usually a small upstream computation. | A safe base implementation is possible, yet robust escaping, missing values, pluralization, locale and formatting rules would enlarge scope. Independent but not coherent with list structure unless forced. | **Exclude** as a core feature |
| Predicate based discovery (`depths`) | General across JSON shaped lists, configurations and results. Actual paths are more actionable than distinct depths. `rrapply` already offers path aware selection. | Base recursion is small for bare lists, but correct traversal policy for data frames, S3/S4 objects, empty nodes and cycles adds design work. Coherent only if paired with path based transformation. | **Transform, conditional** into explicit path records, pending gap validation |
| Hierarchical split/collapse (`divide`, `fasten`) | Partial collapse while retaining ancestry might help simulations and nested results. Basic split/bind is well covered; arbitrary-object preservation is the possible differentiator. | Base list traversal and user supplied combination are feasible. Type preservation and ragged trees are hard. Closely composes with path records; maintenance can be small only with narrow input semantics. | **Consolidate, conditional** around partial structural collapse |
| Structured function evaluation (`dish`, `stratiply`) | Common need, but base `Map()`/`split()` and `purrr` cover pairwise/grouped work. Naming results is generally straightforward. | A generic evaluator would duplicate mapping APIs and broaden error, recycling and parallelism semantics. It could consume path records, but need not be an export. | **Exclude** |
| Structured computational results (`descriptives`, `univariate_associations`) | Provenance is useful beyond statistics; a list of records with input/function IDs works. Model tidiers and table tools cover statistical specialization. | A universal schema for arbitrary results would either be too weak or become a framework. Base records compose well with a structural primitive, but do not justify an independent API yet. | **Transform** into a possible output convention, **exclude** the old functions |
| Type directed mapping (`some_type`, `typly`) | Useful selection pattern, but a predicate plus `lapply()`/`purrr::map_if()` is direct. | Small implementation, low value; unrelated to the proposed core. | **Exclude** |
| Pivot/header/table helpers (`stretch`, `grable`, `univariate_table`) | Existing pivot and statistical table packages offer more complete support. | Reimplementation would take substantial maintenance and dependencies, contradicting both objectives. | **Exclude** |
| Column permutation (`muddle`) | Useful for a particular sensitivity analysis, easily expressed using `sample()`. | Tiny but not coherent with structural scope; a short call is not enough value. | **Exclude** |

**Net assessment:** No candidate currently satisfies all seven criteria strongly enough for immediate release work. The conditional structural pair has the best generality and coherence, but its *incremental* value remains unproven.

## Practical use cases and comparisons

### 1. Locate objects in an irregular API or configuration response

Suppose an API response contains metadata, a tabular payload, and a model result. The operational question is “which branches contain data frames?” A base R solution can recurse and return integer paths while treating data frames and model objects as leaves:

~~~r
response <- list(
  api = list(meta = list(status = 200L),
             payload = data.frame(id = 1:2)),
  model = stats::lm(mpg ~ wt, data = mtcars)
)

find_frames <- function(x, path = integer()) {
  if (is.data.frame(x)) return(list(path))
  if (!is.list(x) || inherits(x, "lm")) return(list())
  unlist(Map(function(child, i) find_frames(child, c(path, i)),
             x, seq_along(x)), recursive = FALSE)
}
find_frames(response)
# A list containing c(1L, 2L)
~~~

This was executed locally. `rrapply` documents a condition callback and access to each node's position and parents [R2], so it should be tried before building an alternative. A hypothetical `locate_nodes(response, is.data.frame)` returning typed paths could make the result reusable for lookup and transformation. That improvement is substantive only if it handles real structures and edge cases more clearly than `rrapply`; fewer characters of code are insufficient.

### 2. Partially collapse nested simulation results

A simulation may be grouped by scenario and seed, with each leaf holding a metric and a model. One wants to collect seed level records within each scenario while keeping the scenario branch and preserving the model object. Base R can do this explicitly:

~~~r
runs <- list(
  north = list(seed1 = list(score = 0.81, model = "fit-A"),
               seed2 = list(score = 0.79, model = "fit-B")),
  south = list(seed1 = list(score = 0.77, model = "fit-C"))
)
by_scenario <- lapply(runs, function(scenario) {
  Map(function(result, seed) list(seed = seed, result = result),
      scenario, names(scenario))
})
names(by_scenario)
# [1] "north" "south"
~~~

The shape and names of the outer level were verified locally with a comparable nested example; the exact illustrative values above are not a benchmark. `collapse::unlist2d(idcols=)` and `rrapply(how="melt"|"bind")` already offer ancestry columns when a rectangular result is acceptable [R2, R6]. The possible gap is a **partial** collapse that keeps arbitrary R leaves as objects, preserves the complete path, and allows a caller supplied combiner without forcing a data frame. An exploratory, **nonexistent** interface might read:

~~~r
# Concept only; no such cheese function exists.
collapse_paths(runs, to_depth = 1L,
               combine = function(records) records,
               keep_path = TRUE)
~~~

This would matter if several real workflows need to transform a ragged tree while preserving identity and original values. It would be unnecessary if `rrapply` or two lines of `lapply()` suffice.

### 3. Evaluate named computations and keep provenance

An analysis compares multiple metrics on multiple inputs. Existing base R functions can produce explicit records without a new mapping framework:

~~~r
inputs <- list(a = c(1, 2, 3), b = c(3, 4, 5))
metrics <- list(mean = mean, median = median)
grid <- expand.grid(input = names(inputs), metric = names(metrics),
                    stringsAsFactors = FALSE)
records <- Map(function(i, m)
  list(input = i, metric = m, value = metrics[[m]](inputs[[i]])),
  grid$input, grid$metric)
~~~

The key design decision is the record schema (IDs, errors, multiple outputs), not the iteration call. `purrr::imap()` and `pmap()` add ergonomic options [R10]. A `cheese` evaluator would need to improve correctness or composability across repeated workflows, not merely wrap `Map()`. For model results, `broom` already supplies standardized tidiers [R11].

### 4. Render computed values independently of computation

A clinical report may compute quartiles once, then choose a display. The locally executed `glue_data()` and `sprintf()` examples above produce `"5 (3, 7)"` from the same values. This cleanly realizes the main motivation of `absorb()`. `gtsummary` also accepts statistics as presentation templates in its table domain [R12, R14]. A hypothetical `cheese` interpolation call would primarily offer syntax preference. There is no demonstrated gap worth a new core function. If repeated keys require joining multiple values, perform that reduction explicitly before interpolation; do not carry forward sequential regex replacement or text evaluation.

## Conditional package identity and conceptual implementation

If the structural gap is validated, the narrow identity would be **path preserving operations on ordinary nested R lists**. It would not be a replacement for `purrr`, a new tree object system, or a statistical table package. The simplest possible shared convention is a *path record*: a list containing an integer index path, optional displayed names, and an unmodified value. Integer positions provide unambiguous access even when names are duplicated or absent; names remain metadata. This is a proposal, not a finalized class or API.

Two possible responsibilities could justify exports:

1. **Discover:** Traverse according to a caller supplied predicate and explicit node/leaf policy; return locations that can be used directly with base indexing.
2. **Transform:** Select a boundary in the hierarchy, collect or combine descendants with their full paths, and preserve untouched outer branches.

An illustrative composition, entirely hypothetical:

~~~r
# No cheese 1.0.0 API has been implemented.
hits <- locate_nodes(runs, predicate = function(x) is.list(x) && !is.null(x$score))
partial <- collapse_paths(runs, to_depth = 1L,
                          combine = function(records) records)
~~~

The proposed primitive should leave computation to user functions. A “record” could be passed to `lapply()`, `vapply()`, `Map()` or a user combiner. Convenience wrappers for splitting data frames, formatting text, calculating statistics or rendering tables would remain outside the core. A second viable direction is **no 1.0.0 package**: publish examples or retain historical documentation that points users to `rrapply`, `collapse`, `glue` and domain packages.

### Dependency and maintenance feasibility

A restricted implementation over ordinary lists can use only base R: recursion, `seq_along()`, `[[`, `lapply()`, and user supplied functions. It should be evaluated as a small library only if the output contract stays narrow. The dependency target is **zero external runtime Imports**; base/recommended packages can be used where appropriate. Development only testing and documentation packages are a separate choice. No new dependency is justified by this assessment.

The main costs are semantic, not the recursive loop:

| Decision | Why it matters |
|---|---|
| What is a traversable node? | Data frames, model objects and other list backed classes must not be silently dismantled. An explicit predicate may be safer than a clever default. |
| Do matches stop traversal? | A matching parent may contain matching descendants. The result contract must specify whether both appear. |
| How are ragged and empty branches represented? | Fixed depth algorithms can drop shorter branches or zero length nodes. |
| What does “collapse” promise? | Arbitrary R objects cannot always be row bound. A user supplied combiner should own simplification and type rules. |
| How is identity represented? | Names can be absent, duplicated, empty, or changed. Paths by integer position are stable only for an unchanged tree. |
| What is preserved? | Attributes, classes, order, missing values, NULL elements and errors need explicit tests; “lossless” must have a precise meaning. |
| How are very deep/large structures handled? | Recursion depth, copying, stack use and repeated path allocation may dominate performance. No benchmark has been run. |
| What R version is supported? | The legacy `R >= 3.4.0` baseline need not be inherited, but changing it is a design decision. |

Avoid promising round trips for general object graphs, environments, reference objects or cyclic structures. Ordinary R lists are a reasonable initial boundary. If robust support requires recreating `rrapply`'s traversal infrastructure, zero dependencies would not be a sufficient reason to duplicate it.

## Alternatives, open questions, and decision gates

| Direction | Advantage | Cost / reason to decline now |
|---|---|---|
| **A. No new package (recommended now)** | Lowest maintenance; use established tools; keeps 0.1.4 historical | Some niche structural workflows may still require custom code |
| **B. Narrow base R structural package (conditional)** | Coherent identity; potentially reusable paths and partial collapse; zero external runtime dependencies feasible | Incremental benefit over `rrapply`/`collapse` unverified; traversal semantics require careful design |
| **C. Broad functional/statistical toolkit** | Familiarity with legacy examples | Duplicates mapping, pivoting, templating and table packages; conflicts with both primary objectives |

Before formal package design, resolve these questions collaboratively:

1. Produce two or three real, current workflows where a partial collapse must retain arbitrary objects and full ancestry. What code is used today, and what failure or repeated complexity motivates change?
2. Execute those workflows with `rrapply` 1.2.8 and `collapse` 2.1.9. Record output shape, class preservation, error handling and lines of *conceptual* code, not just call length. Does a gap remain?
3. Decide whether path discovery alone is useful when `rrapply` is available, and whether discovery and transformation need a shared path record.
4. Choose explicit traversal and matching semantics on ragged, empty, unnamed and classed lists. What would users reasonably expect?
5. Decide the supported R baseline and whether “zero dependencies” is a hard constraint or a preference subordinate to net utility.
6. If the structural gain is small or local to one project, decline 1.0.0 rather than creating a new package for interface preference.

These are research and design gates, not a delivery roadmap. No function signatures or implementation sequence are approved by this document.

## References and research limitations

### Repository sources

- [S1: `R/FUNCTIONS.R`](../../R/FUNCTIONS.R), all definitions and internal composition, assessed at commit above.
- [S2: `DESCRIPTION`](../../DESCRIPTION) and [`NAMESPACE`](../../NAMESPACE), version, dependencies and exports.
- [S3: general vignette](../../vignettes/cheese.Rmd), [descriptive table vignette](../../vignettes/describe.Rmd), [manual pages](../../man), [README](../../README.Rmd), and [NEWS](../../NEWS.md).

### External primary documentation consulted (accessed 2026-12-03)

- [R1: R base `rapply()` manual](https://stat.ethz.ch/R-manual/R-devel/RHOME/library/base/html/rapply.html) and [`unlist()` manual](https://stat.ethz.ch/R-manual/R-devel/library/base/html/unlist.html).
- [R2: `rrapply` reference](https://jorischau.github.io/rrapply/reference/rrapply.html) and [CRAN package page, version 1.2.8](https://cran.r-project.org/web/packages/rrapply/index.html).
- [R3: `purrr::map_depth()`](https://purrr.tidyverse.org/reference/map_depth.html), [`modify_tree()`](https://purrr.tidyverse.org/reference/modify_tree.html), and [`pluck()`](https://purrr.tidyverse.org/reference/pluck.html).
- [R4: `purrr::modify_in()`](https://purrr.tidyverse.org/reference/modify.html).
- [R5: R base `split()`](https://search.r-project.org/R/refmans/base/html/split.html) and [stats `aggregate()`](https://search.r-project.org/R/refmans/stats/html/aggregate.html).
- [R6: `collapse` list processing manual](https://cran.r-project.org/web/packages/collapse/refman/collapse.html) and [CRAN package page, version 2.1.9](https://cran.r-project.org/web/packages/collapse/index.html).
- [R7: `tidyr::nest()`](https://tidyr.tidyverse.org/reference/nest.html) and [rectangling index](https://tidyr.tidyverse.org/reference/).
- [R8: `purrr::list_rbind()`](https://purrr.tidyverse.org/reference/list_c.html).
- [R9: `data.table::rbindlist()`](https://search.r-project.org/CRAN/refmans/data.table/html/rbindlist.html).
- [R10: `purrr::imap()`](https://purrr.tidyverse.org/reference/imap.html), [`pmap()`](https://purrr.tidyverse.org/reference/pmap.html), and [`dplyr::across()`](https://dplyr.tidyverse.org/reference/across.html).
- [R11: `broom` overview](https://broom.tidymodels.org/).
- [R12: `glue::glue_data()`](https://glue.tidyverse.org/reference/glue.html).
- [R13: `tidyr::pivot_wider()`](https://tidyr.tidyverse.org/reference/pivot_wider.html) and [`skimr::skim()`](https://docs.ropensci.org/skimr/reference/skim.html).
- [R14: `gtsummary::tbl_summary()` tutorial](https://www.danieldsjoberg.com/gtsummary/articles/tbl_summary.html) and [`add_p()` reference](https://www.danieldsjoberg.com/gtsummary/reference/add_p.tbl_summary.html).
- [R15: `data.tree` CRAN package page](https://cran.r-project.org/web/packages/data.tree/index.html).
- [R16: `rlist::list.search()` manual](https://search.r-project.org/CRAN/refmans/rlist/html/list.search.html).

The ecosystem survey is substantive but not exhaustive. Current web documentation and locally installed packages can differ in version; the specific installed versions used for experiments are listed above. `rrapply`, `collapse`, `rlist`, `data.tree`, `broom`, `skimr` and `gtsummary` were not installed or executed for this assessment. Their cited capabilities were verified from primary documentation only. No performance study, user interviews, reverse dependency analysis, or compatibility test across R versions was performed. These limits are material to the conditional recommendation.
