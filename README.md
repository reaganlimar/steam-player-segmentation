# Player Types on Steam

Segmenting 280,706 Steam reviewers by engagement and reviewing behavior using k-means clustering in R.

📄 **[Read the full report (PDF)](reports/Player%20Types%20on%20Steam%20R.pdf)**

![Segment profiles](screenshots/fig5_profiles.png)

Five segments emerged: Collector-Writers, Casual Brief Reviewers, Deep Players, Prolific Reviewers and Early Access Explorers. They overlap considerably, so they describe tendencies rather than strict types.

## Reproduce

1. Download `steam_new.json` from the [Steam datasets page (Version 2: Review Data)](https://cseweb.ucsd.edu/~jmcauley/datasets.html#steam_data) into a `steam-data/` folder.
2. Run `python convert-data.py`.
3. Run `steam-player-segmentation.R` in R (requires data.table, ggplot2 and cluster).

## License

Code is licensed under the [MIT License](LICENSE). The dataset is not included; see [data/README.md](data/README.md) for its source and citations.
