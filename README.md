# VOICE_TCR

Code and dataset for performing COVID-specific TCR analysis in healthy controls and patients undergoing cancer therapy

---

This repository hosts scripts that will be used for analyzing the TCR dataset from the VOICE cohort. 

The dataset was generated from ADAPTIVE Biotech, some of the summary statistics attached by them are used to characterize vaccine responses


## Repository Structure

```text
VOICE_TCR/
├── README.md
├── call_analysis_script.R
├── clonality_check.R
├── input_files/
│   ├── samples_info.txt
│   ├── clonality_info.txt
│   └── Adaptive_calls_output.xlsx
```

## File-specifics

### Root

- `README.md` — Documentation.
- `call_analysis_script.R` — documented R script used for performing COVID-specific (spike- and non-spike-specific) TCR analysis. Here, assignment of COVID enriched TCRs is based on a classifier developed by Adaptive Biotechnologies (described here - doi.org/10.1172/jci.insight.150070) 
- `clonality_check.R` — documented R script to annotate the per-sample clonality measures.
  
### `input_files/`

- `samples_info.txt` — Text file containing per-individual therapy and vaccination information used to stratify individuals
- `clonality_info.txt` — Text file containing per-individual clonality measure
- `Adaptive_calls_output.xlsx` — Excel sheet containing the per-individual COVID-based TCR enrichment score along with classifier output (TCR enriched: TRUE/FALSE)
