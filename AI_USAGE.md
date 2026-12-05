# AI Usage and Validation

## 1. Purpose

This document records the use of artificial intelligence tools during the development of the SPIDER R package for the R Programming for Data Science final project at Auburn University.

AI assistance was used to support project organization, software development, debugging, documentation, testing, and learning. All group members remain responsible for understanding, reviewing, testing, and validating their contributions.

## 2. AI Systems Used

| Group Member | AI System | Purpose | Conversation Link or Export |
|---|---|---|---|
| Emir Karabiber | OpenAI ChatGPT | Project organization, package engineering, implementation, testing, debugging, and documentation | [Emir OpenAI ChatGPT Export](https://chatgpt.com/share/6b1324a7-46c8-83e9-bbf2-85fe76b7f6c7)|
| Conley Menifee | To be completed by Conley | Pending | Pending |
| Dawson Miskelly | Anthropic Claude Code | Project review, report text and analysis code, package fixes and tests | [dawson_claude_code_chat.txt](dawson_claude_code_chat.txt) |

## 3. Individual AI Usage

### 3.1. Conley Menifee

**AI systems used:**

ChatGPT and Gemini

**Purpose of assistance:**

Help with bug fixes, creation of both functions, and explanations about the process of selection as well as specifics about the function. Also help with creation of DESIGN.md.

**Affected files or functions:**

Any code for the functions: spider and spider_diversity are affected. DESIGN.md was created with AI assisted but all words are mine.

**Conversation links or exports:**
Examples messages to me from my prompts:
-Lower-is-better orientation: Retention (<= threshold) and fallback (which.min) assume smaller criterion values are better (such as AIC or BIC). Metrics where higher values are better (such as R^2 or log-likelihood) require reversing the comparison and tie-breaker.
-I have updated spider_documentation.md using your exact wording, formatting the section headers as Markdown headings (# and ##) and wrapping your [object] names in inline code ticks so they render cleanly without being parsed as Markdown links.

**Modifications and validation:**
Examples messages to me from my prompts:
-Clean stop when all candidates fail: Added clean_stop() so that if every model fails at dimension 1 (all(is.na(singleton_scores))) or at any higher dimension (!any(valid_mask)), the function records the reason in meta$stopping_reason and meta$errors, names completed dimensions cleanly, and returns a valid "spider" object rather than aborting with an unformatted stop(...).
-Got it—instead of dropping rows from selected_group or calling na.omit(), each dimension e records a logical (or indicator) vector in too_similar[[e]] aligned with the rows of selected_group[[e]], flagging which selected models are too similar to a previously kept model.
ssues in the similarity checker & return block
-Infinite while loop: e starts at 1 and is never incremented (e <- e + 1L), so while (e < length(selected_group)) loops forever whenever length(selected_group) > 1.
-Wrong loop bounds (seq_len(selected_group[[e]])): selected_group[[e]] is a matrix, not a count. Calling seq_len(matrix) in R uses length(matrix) (rows × columns) rather than nrow(selected_group[[e]]).

### 3.2. Emir Karabiber

**AI system used:** OpenAI ChatGPT.

**Development period:** December 2026.

#### Purpose of Assistance

ChatGPT was used to assist with:

- Understanding the final project requirements.
- Organizing group responsibilities and GitHub tasks.
- Planning the R package structure.
- Preparing package configuration files.
- Implementing S3 methods and model extraction.
- Developing automated tests.
- Identifying and reproducing implementation bugs.
- Generating and correcting package documentation.
- Performing preliminary package checks.
- Troubleshooting package installation and development commands.
- Preparing and organizing AI usage documentation.

#### Affected Files and Components

- GitHub project task list and development planning.
- DESCRIPTION
- NAMESPACE
- README.md
- AI_USAGE.md
- .gitignore
- .Rbuildignore
- spider.Rproj
- R/spider_methods.R
- R/extract_models.R
- tests/testthat.R
- tests/testthat/test-methods.R
- tests/testthat/test-baseline.R
- tests/testthat/test-invariants.R
- tests/testthat/test-edge-cases.R
- Generated documentation under man/
- vignettes/sections/bug_report.Rmd

AI assistance included initial code generation, documentation drafts, testing strategies, debugging suggestions, and subsequent revisions.

#### Conversation Links or Exports

- Main SPIDER final project development conversation: [Emir OpenAI ChatGPT Export](https://chatgpt.com/share/6b1324a7-46c8-83e9-bbf2-85fe76b7f6c7)

#### Package Methods and Model Extraction

ChatGPT assisted with the initial implementation of the following functions:

- print.spider()
- summary.spider()
- plot.spider()
- extract_models()

A controlled mock SPIDER object was constructed to validate these functions independently of the baseline algorithm.

Human validation included:

- Executing all four functions in RStudio.
- Confirming that eight evaluated models and six retained models were reported correctly.
- Verifying dimension-specific summary statistics.
- Visually inspecting the generated bar plot.
- Confirming that the extracted data frame contained eight rows and five columns.
- Successfully executing seven stopifnot() assertions.

All preliminary manual checks passed.

#### Automated Method Testing

Date: December 2–3, 2026.

ChatGPT assisted with the development of automated tests for the S3 methods and model extraction function.

The tests were executed in RStudio using controlled mock SPIDER objects.

Observed results:

| Metric | Result |
|---|---:|
| Passed assertions | 41 |
| Failed assertions | 0 |
| Test warnings | 0 |
| Skipped assertions | 0 |

Additional DESCRIPTION formatting warnings were identified outside the test assertions and subsequently addressed.

These tests verified method behavior, output structure, criterion alignment, model selection indicators, canonical model keys, single-row matrices, and selected invalid-input conditions.

#### Baseline, Invariant, and Edge-Case Testing

Date: December 2, 2026.

ChatGPT assisted with developing automated tests based on the required SPIDER object structure and algorithmic behavior.

The tests addressed:

- Required SPIDER object components.
- Candidate matrix dimensions.
- Alignment between candidate models and criterion values.
- Predictor ordering and duplicate prevention.
- Validity of retained model indices.
- Empirical quantile thresholds.
- Parent-child relationships between model dimensions.
- Reproducibility under fixed random seeds.
- Candidate sampling behavior.
- Single-row matrix preservation.
- Invalid-input handling.
- Tied criterion values.
- Failed or nonfinite model evaluations.
- Clean stopping behavior.

The tests were executed against the baseline implementation available during development.

The results exposed multiple inconsistencies between the implementation and the expected object structure and algorithmic behavior. These findings were communicated to the baseline algorithm developer.

The tests were retained rather than weakened to accommodate the incomplete implementation.

Final verification against the integrated baseline and variant remains pending.

#### Verification of Warning-Handler Correction

Date: December 3, 2026.

An AI-assisted review identified an inconsistent warning-handler function name in SPIDER_source.R.

The failure was reproduced using synthetic data generated with seed 123 and a decimal p_max argument.

The observed error was:

    could not find function "add_warning"

The issue was documented and communicated to Conley Menifee.

Conley corrected the implementation in Git commit 9071386.

The original reproducible example was executed again after obtaining the corrected source code.

Observed results:

- Returned object class: spider.
- Warning message correctly recorded.
- Completed search depth: 2.
- Original undefined-function error eliminated.

The correction was manually verified. A regression test was also prepared to detect recurrence of this issue.

#### Package Documentation and Installation

Date: December 3, 2026.

ChatGPT assisted with preparing roxygen2 documentation and generating package help files.

The generated documentation and NAMESPACE were inspected manually.

The development package was loaded using devtools::load_all(), and the automated method tests were executed again.

Observed results:

- Passed assertions: 41.
- Failed assertions: 0.
- Test warnings: 0.
- Skipped assertions: 0.

The development package was subsequently built and installed locally using devtools::install().

After restarting the R session, the installed package was loaded successfully using library(spider).

The documentation examples for print.spider(), summary.spider(), and plot.spider() were executed successfully against the installed package.

Documentation placement and installation-command issues encountered during this process were corrected through manual inspection and repeated execution.

#### Preliminary Package Checks

Date: December 3, 2026.

The following command was used to perform a preliminary package check:

```r
devtools::check(
  document = FALSE,
  vignettes = FALSE,
  args = c("--no-tests", "--no-manual")
)
```

The initial preliminary check returned:

- Errors: 0.
- Warnings: 0.
- Notes: 1.

The remaining note concerned the stats dependency, which was declared in DESCRIPTION but was not yet used by the integrated package functions.

A subsequent check confirmed successful execution of the S3 documentation examples but identified an additional documentation warning involving the temporary extract_models() example.

The problematic example was replaced with a runnable mock-object example.

These preliminary checks excluded automated tests, vignettes, and the package manual. Therefore, they do not constitute final verification of the complete SPIDER package.

### Final Package Integration and Validation

Date: December 4, 2026

AI system: OpenAI ChatGPT

ChatGPT assisted with planning the final package validation procedure, including repository inspection, automated testing, manual integration testing, and package checks.

The completed package was independently tested in RStudio after synchronizing with the main GitHub branch.

All five automated test suites completed successfully, including baseline, invariant, edge-case, S3 method, and diversity variant tests.

A reproducible manual baseline test using 200 observations, 12 predictors, and seed 123 produced:

- Completed dimensions: 4
- Screened predictors: 10
- Evaluated models: 72
- Retained models: 58
- Recorded warnings: 0
- Recorded errors: 0

The printed output, summary statistics, extracted models, visualization, and returned object structure were inspected.

The final package check was executed using:

```r
devtools::check(
  document = TRUE,
  vignettes = TRUE,
  args = "--no-manual"
)
```

Results:

- Errors: 0
- Warnings: 0
- Notes: 0
- Check duration: 22.2 seconds

Package installation, documentation examples, automated tests, dependency checks, and vignette rebuilding all completed successfully. The PDF reference manual was excluded from the check.

### 3.3. Dawson Miskelly

**AI systems used:**

Anthropic Claude Code.

**Purpose of assistance:**

Reviewing the project against the assignment, drafting and revising report text and analysis code, and fixing and testing the package code.

**Affected files or functions:**

- `vignettes/`
- `R/spider.R`
- `tests/testthat/test-variant.R`

**Conversation links or exports:**

- Claude Code session export: [dawson_claude_code_chat.txt](dawson_claude_code_chat.txt)

**Modifications and validation:**

All AI output was reviewed before use. Code was validated with the package test suite and `R CMD check`, and the report was knitted after each change. Report claims that turned out to be inaccurate were corrected.

## 4. Specific AI Validation Examples

The following examples document situations in which AI-generated suggestions were independently tested, corrected, or modified.

### Example 1 — Validation of AI-Assisted S3 Methods

**Group member:** Emir Karabiber.

**Original AI suggestion:** Implement print.spider(), summary.spider(), plot.spider(), and extract_models() using the required SPIDER object structure.

**Affected files:**

- R/spider_methods.R
- R/extract_models.R
- tests/testthat/test-methods.R

**Validation method:** Constructed a controlled mock SPIDER object with known candidate models, criterion values, retention indices, and thresholds. Executed the functions manually and developed automated tests.

**Decision:** Retained the proposed implementations after verifying their behavior against the controlled object.

**Result:** Seven manual assertions and 41 automated method assertions passed. Compatibility with the final baseline implementation requires additional verification.

**Conversation reference:** Main SPIDER final project development conversation.

### Example 2 — Warning-Handler Bug Reproduction

**Group member:** Emir Karabiber.

**Original AI suggestion:** An inconsistent warning-handler name could cause an undefined-function error when a decimal p_max argument was supplied.

**Affected file:** SPIDER_source.R.

**Identified issue:** The warning-handler function was defined as add_add_warning(), while the implementation called add_warning().

**Validation method:** Generated reproducible synthetic data using seed 123 and executed spider() with p_max = 2.5.

**Observed result:**

    could not find function "add_warning"

**Correction:** Communicated the reproduced failure to the baseline developer. Conley corrected the function name in commit 9071386.

**Final result:** The original error was eliminated, the warning was recorded correctly, and the function returned an object of class spider.

**Conversation reference:** Main SPIDER final project development conversation.

### Example 3 — Correction of Documentation Example Placement

**Group member:** Emir Karabiber.

**Original AI suggestion:** Add runnable mock-object examples to the roxygen2 documentation for the three S3 methods.

**Affected files:**

- R/spider_methods.R
- man/print.spider.Rd
- man/summary.spider.Rd
- man/plot.spider.Rd

**Identified issue:** During insertion, the examples were placed in incorrect documentation blocks. The print documentation contained no example, the summary documentation contained the print example, and the plot documentation contained multiple examples.

**Validation method:** Inspected the generated documentation using tools::Rd2txt().

**Correction:** Reorganized the roxygen2 blocks so each function had exactly one corresponding example.

**Final result:** Regenerated the documentation, installed the package locally, and successfully executed all three S3 documentation examples.

**Conversation reference:** Main SPIDER final project development conversation.

### Example 4 — Correction of an Incompatible Installation Command

**Group member:** Emir Karabiber.

**Original AI suggestion:**

```r
devtools::install(
  dependencies = FALSE,
  upgrade = "never",
  build_vignettes = FALSE
)
```

**Identified issue:** The installed version of devtools required the upgrade argument to be a logical value.

**Observed error:**

    upgrade must be a single TRUE, FALSE, or NA

**Validation method:** Executed the suggested command in RStudio and inspected the resulting error.

**Correction:** Replaced the incompatible argument with upgrade = FALSE.

```r
devtools::install(
  dependencies = FALSE,
  upgrade = FALSE,
  build_vignettes = FALSE
)
```

**Final result:** The package was successfully built, installed, and loaded in a restarted R session.

**Conversation reference:** Main SPIDER final project development conversation.

### Example 5 — Replacement of a Problematic Documentation Example

**Group member:** Emir Karabiber.

**Original AI suggestion:** Use a temporarily non-executed example for extract_models() while the baseline algorithm was unavailable.

**Affected files:**

- R/extract_models.R
- man/extract_models.Rd

**Identified issue:** A subsequent package check reported that the generated documentation contained an unrecognized dontrun tag.

**Validation method:** Executed devtools::check() and inspected the documentation warning.

**Correction:** Replaced the temporary example with a runnable mock SPIDER object that does not depend on the unfinished baseline implementation.

**Result:** The problematic example was replaced and the documentation changes were committed. The final package check result should be recorded after verification.

**Conversation reference:** Main SPIDER final project development conversation.

## 5. Responsible AI Use

AI-generated suggestions were treated as development assistance rather than authoritative solutions.

Code and documentation were reviewed through manual inspection, reproducible examples, automated testing, package installation, and package development checks.

Incorrect or incompatible AI suggestions were corrected when identified. Successful execution of individual functions was not treated as proof that the complete SPIDER algorithm was correct.

The SPIDER Algorithm Specification and final project instructions remain the authoritative sources for implementation requirements.

Each group member remains responsible for understanding and validating their individual contributions.

## 6. External Sources and Attribution

The following resources were used or referenced during package engineering and validation:

- Final project instructions provided through the R Programming for Data Science course at Auburn University.
- SPIDER Algorithm Specification provided for the project.
- R package documentation for devtools, roxygen2, testthat, stats, and graphics.
- OpenAI ChatGPT, as documented in the preceding sections.

Additional external sources, code attribution, and applicable license information should be recorded by each group member where relevant.

## 7. Final Validation Status

The integrated SPIDER package was independently tested
after synchronizing with the main GitHub branch.

### Automated Testing

- Passed assertions: 573
- Failed assertions: 0
- Errors: 0
- Warnings: 0
- Skipped assertions: 0

The automated tests cover the baseline algorithm, edge cases,
structural invariants, S3 methods, model extraction, and the
diversity variant.

### Manual Integration Testing

Both the baseline and diversity variant were executed using
reproducible synthetic data containing 200 observations
and 12 predictors.

The baseline evaluated 72 models and retained 58 models.

The diversity variant, using a Jaccard similarity tolerance
of 0.5, evaluated 72 models and retained 38 models.

Both searches completed four model dimensions and returned
objects of class spider.

### Package Check

The integrated package was checked using:

    devtools::check(
      document = TRUE,
      vignettes = TRUE,
      args = "--no-manual"
    )

Results:

- Errors: 0
- Warnings: 0
- Notes: 0

Package installation, documentation examples, automated
tests, and vignette rebuilding completed successfully.

The PDF reference manual was excluded from this check.