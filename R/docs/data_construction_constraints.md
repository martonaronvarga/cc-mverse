# Eligibility

[Data construction](../functions/data_construction.R) is shared by the pipeline and exploratory notebook. The audit files in the input cache retain unfiltered indexed responses, original study rows, previous fields, history disagreements, block accuracy, condition counts, participant exclusions and stage totals. Trial counts are response or probe counts after event selection.

1. Construct [histories within study and participant](source_previous_trial_semantics.md).
2. Require at least 70% accuracy across nonpractice trials with recorded correctness and in each scored block.
3. Keep nonpractice, correct-after-correct trials with complete congruency labels and positive finite RT. Exclude first trials of blocks.
4. Require four nonempty participant cells. The minimum cell count divided by the maximum must reach 0.5.
5. Freeze that cohort and assign four equally spaced trial-rank bins within participants before fitting branches.

The previous-trial audit accepts an unfiltered indexed CSV as its first argument. Reconstructing lags on eligible trials alone would skip omitted events. A separate prior-label sensitivity is available in the launcher.
