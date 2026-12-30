# Predicting Football Match Attendance

Regression analysis in R of attendance at professional league matches, using information known before kick-off: stadium size, squad and top-player market values, league, weekday and month.

The final model is weighted least squares on 50,436 matches from 25 leagues (R² = 0.86). Full write-up in [report.pdf](report.pdf).

## Files

- `malek_sourcecode.R`: the whole analysis
- `MalekAhmeddat.csv`: match data (Transfermarkt data via Kaggle)
- `Panel.cor.R`: helper for the scatterplot matrix (course material)

## Run

Run `Rscript malek_sourcecode.R` or source it in R on Windows (the plots use `windows()`). Output goes to `figures/`.
