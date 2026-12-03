# AI Usage and Validation

## 1. Purpose

This document records the use of artificial intelligence tools during the development of the SPIDER R package.

AI assistance is used to support development, debugging, documentation and learning. All group members remain responsible for understanding, reviewing, testing and validating their contributions.

## 2. AI Systems Used

| Group Member | AI System | Purpose | Conversation Link or Export |
|---|---|---|---|
| Emir  | OpenAI ChatGPT | Project organization, package structure and development guidance | To be added |
| Conley | To be completed by Conley | | |
| Dawson | To be completed by Dawson | | |

## 3. Individual AI Usage

### 3.1. Conley

**AI systems used:**

To be completed.

**Affected files or functions:**

To be completed.

**Conversation links or exports:**

To be completed.

**Modifications and validation:**

To be completed.

### 3.2. Emir Karabiber

**AI system used:** OpenAI ChatGPT.

**Purpose of assistance:**

- Understanding the final project requirements.
- Organizing group responsibilities and GitHub tasks.
- Planning the R package structure.
- Preparing initial package configuration files.
- Planning package methods and automated tests.

**Affected files and components:**

- GitHub project task list.
- DESCRIPTION.
- NAMESPACE.
- README.md.
- AI_USAGE.md.
- .gitignore.
- .Rbuildignore.
- spider.Rproj.
- Initial testing infrastructure.

**Conversation links or exports:**

To be added.

**Modifications and validation:**

The proposed package configuration and documentation will be reviewed against the project instructions and validated using R package development tools. Actual validation results and modifications will be recorded as development progresses.

AI assistance:
- Initial implementation of print.spider(), summary.spider(),
  plot.spider(), and extract_models().
- Roxygen2 documentation.
- Construction of a controlled mock SPIDER object.
- Suggestions for correctness checks.

Human validation:
- Executed all four functions independently in RStudio.
- Verified that 8 evaluated models and 6 retained models
  were reported correctly.
- Verified the dimension-specific summary statistics.
- Visually inspected the generated bar plot.
- Confirmed that the extracted data frame contained
  8 rows and 5 columns.
- Executed seven stopifnot() assertions successfully.

Result:
All preliminary manual checks passed. Compatibility with
the completed baseline algorithm remains to be verified.



### Automated Testing and Failure Analysis

Date: December 2, 2026

AI system: ChatGPT

#### Automated Method Testing

ChatGPT assisted with the development of automated
tests for the S3 methods and model extraction function.

The tests were executed independently in RStudio
using a controlled mock SPIDER object.

Observed results:

- Passed assertions: 41
- Failed assertions: 0
- Test warnings: 0
- Skipped assertions: 0

Additional DESCRIPTION formatting warnings were
identified outside the test assertions.

#### Identification of an Implementation Bug

During an AI-assisted review of SPIDER_source.R,
an inconsistent warning-handler name was identified.

The AI suggested that providing a decimal p_max
argument could reproduce the failure.

This suggestion was tested manually using reproducible
synthetic data with seed 123.

The observed error was:

    could not find function "add_warning"

The original failure was successfully reproduced.
A correction was proposed and documented for review
by the baseline algorithm developer.

Verification of the corrected implementation remains
pending.


### Verification of Warning-Handler Correction

Date: December 3, 2026

AI system: ChatGPT

An earlier AI-assisted code review identified an
inconsistent warning-handler function name.

The original failure was independently reproduced
in RStudio and communicated to the baseline
algorithm developer.

Conley Menifee corrected the implementation in
Git commit 9071386.

The original reproducible example was executed again
after obtaining the corrected source code.

Observed results:

- Returned object class: spider
- Warning message correctly recorded
- Completed search depth: 2
- Original undefined-function error eliminated

The proposed correction was therefore manually
verified against the actual implementation.

### Package Documentation and Loading Validation

Date: December 3, 2026

AI system: ChatGPT

Roxygen2 documentation was generated using
devtools::document().

The generated documentation and NAMESPACE were
inspected manually.

The package was loaded using devtools::load_all(),
and the automated method tests were executed again.

Results:

- Passed assertions: 41
- Failed assertions: 0
- Warnings: 0
- Skipped assertions: 0

Full baseline and variant integration remains pending.

### 3.3. Dawson

**AI systems used:**

To be completed.

**Affected files or functions:**

To be completed.

**Conversation links or exports:**

To be completed.

**Modifications and validation:**

To be completed.

## 4. Specific AI Validation Examples

The group will document at least three specific examples in which AI-generated suggestions were tested, corrected, rejected or substantially modified.

### Example 1

- Group member:
- Original AI suggestion:
- Affected file or function:
- Identified issue:
- Validation method:
- Correction or decision:
- Final result:
- Conversation reference:

### Example 2

- Group member:
- Original AI suggestion:
- Affected file or function:
- Identified issue:
- Validation method:
- Correction or decision:
- Final result:
- Conversation reference:

### Example 3

- Group member:
- Original AI suggestion:
- Affected file or function:
- Identified issue:
- Validation method:
- Correction or decision:
- Final result:
- Conversation reference:

## 5. Responsible AI Use

All AI-generated code and explanations must be reviewed by the group. Suggestions are not considered correct solely because they were generated by an AI system.

The group will verify correctness through automated testing, reproducible examples, package checks and comparison with the SPIDER Algorithm Specification.

## 6. External Sources and Attribution

External code, documentation and explanations used during development will be recorded here, with appropriate attribution and license information where applicable.