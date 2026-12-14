# Audit data contract

The five raw study exports feed [construction](data_construction_constraints.md). Every eligible trial has a unique source row, study identifier, participant identifier, trial index, within-participant trial bin, block index, ±1 current and prior labels, and positive raw RT. Source-specific rows remain available for provenance.

A processed data ID combines fraction, draw, transformation, trimming rule, effect condition and stripping method, separated by double underscores. A model branch adds the model name between trimming rule and effect condition. The observed condition always uses method none. Planned IDs, realized filenames and model results must agree exactly.

Participant and row hashes describe the pre-trimming draw. The membership check requires an ordered subset of those rows and unchanged labels after trimming. The per-branch model table distinguishes input size from the number of participants and observations used for inference. See the [output contract](pipeline_reproducibility.md) and [rate definitions](rate_estimand_labels.md).
