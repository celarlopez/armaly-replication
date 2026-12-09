# How Far Does Judicial Legitimation Reach?

This project reproduces Table 3 and reconstructs Figure 4 from Armaly et al.’s study of Christian nationalism and the U.S. Supreme Court. It extends the analysis by testing whether a vignette about Justice Samuel Alito increased acceptance of religious considerations in judicial decisions more than it increased acceptance of personal considerations.

## Paper

- [Final paper (PDF)](Lopez_Armaly_Replication.pdf)
- [Quarto source](Lopez_Armaly_Replication.qmd)

## Repository contents

- `code/` contains the R scripts for data preparation, replication, and extension.
- `data/` contains the data used in the analysis.
- `output/` contains the tables and figures used in the paper.

## Reproduction

Open `armaly_replication_lopez.Rproj` in RStudio and run the numbered R scripts in `code/` in order from the repository root. To render the paper from the saved outputs, run `quarto render Lopez_Armaly_Replication.qmd --to pdf` from the repository root.
