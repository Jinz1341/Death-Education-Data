# Analysis without age-based exclusions

Both studies were analyzed using all available eligible records from the original source data. No participant was excluded because of an age restriction.

- **Study 1 (N = 250).** Participants were grouped by recorded grade (124 in Grade 4 and 126 in Grade 8). Eleven participants with missing exact age had usable outcome data and were retained. Age descriptives use the 239 available ages.
- **Study 2 (N = 190).** All ages among otherwise eligible participants were retained (8–16 years). Two records already outside the analytic sample remained excluded. The sample contributes 2,660 item responses (190 participants × 2 assessments × 7 items). The Study 2 allocation and time scores used in the analysis were checked against the original questionnaire records.

## Files

- [Study 1](results/study1/): pooled paired comparisons, baseline and demographic comparisons, narrative-version tests, and data checks.
- [Study 1 grade comparisons](results/study1-grade-comparison/): cohort descriptives and paired comparisons, direct contrasts of change, and the joint resource-allocation comparison. [The Holm table](results/study1-grade-comparison/grade_change_holm.csv) covers four grade contrasts (ln(k) and the three allocation outcomes). It provides the raw and adjusted p values. Confidence intervals and p values elsewhere retain their original unadjusted reporting.
- [Study 2](results/study2/): paired comparisons, narrative-version tests, the joint resource-allocation comparison, stated-use counts, and participant-clustered choice and intention model tests. The choice model includes purpose in the assessment-by-purpose interaction. The table reports the assessment and interaction tests relevant to the manuscript, along with the item term.
- [Figures 1–4](figures/): manuscript figures in vector PDF format.

Pre–post changes are posttest minus pretest. Resource-allocation changes are percentage points. Without a neutral or no-exposure comparison condition, the results describe changes observed across assessments around the narrative and reflection session.

## Reproducibility

This update shares aggregate statistical outputs and figures. The full original source files and the expanded participant-level analysis inputs are held separately by the research team. The files in the repository's top-level `data/` directory correspond to the earlier 230/184-participant release and will produce those earlier results with the top-level analysis scripts.

From the repository root, run `Rscript analysis/no-age-filter/verify_results.R` to check the published sample counts, confidence intervals, p values, Holm adjustment, and selected aggregate results. Re-estimating the models requires the 250/190-participant analysis inputs.
