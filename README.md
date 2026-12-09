# Death Education Studies: Data and Analysis Materials

This repository provides aggregate results, manuscript figures, and verification code for two school-based studies of death-related narratives and intertemporal decision-making.

## Analysis without age-based exclusions

Both studies used all eligible records from the original source data. No participant was excluded because of an age restriction.

- **Study 1 (N = 250):** 124 participants in Grade 4 and 126 in Grade 8, grouped by recorded grade.
- **Study 2 (N = 190):** 2,660 item-level responses across two assessments.

This version supersedes the earlier age-restricted analysis.

## Materials

- [Analysis details and verification instructions](analysis/no-age-filter/README.md)
- [Aggregate results](analysis/no-age-filter/results/)
- [Manuscript figures](analysis/no-age-filter/figures/)
- [Results verification script](analysis/no-age-filter/verify_results.R)

From the repository root, run `Rscript analysis/no-age-filter/verify_results.R` to verify the published summary results. Participant-level inputs are not included in this release and are required to re-estimate the models.

The studies used pretest–posttest designs without a neutral or no-exposure comparison condition. The results describe observed changes across assessments and do not isolate a causal effect of the narrative-and-reflection session.

## Citation

Jin Zhang and Yangyang Jin contributed equally and share first authorship. Xiaotian Wang is the corresponding author. Repository citation metadata are provided in [CITATION.cff](CITATION.cff).
