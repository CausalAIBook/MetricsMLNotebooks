# Book outputs for Applied Causal ML

This branch regenerates the numbers, tables and figures of the book from the notebooks. Running `make_book_outputs.sh` (macOS / Linux) or `make_book_outputs.py` (also Windows) executes only the notebooks that produce something used in the book and writes the results to one folder per chapter.

Currently covered: **Chapters 1–4 and 8–11** (Chapters 5–7 have no tables or figures from the notebooks).

## Running

```bash
./make_book_outputs.sh --setup        # once: install the R (and Python) packages the notebooks need
./make_book_outputs.sh                # all chapters
./make_book_outputs.sh 2 4            # only Chapters 2 and 4
./make_book_outputs.sh -j 4           # run up to 4 notebooks in parallel
./make_book_outputs.sh --missing      # only notebooks whose outputs are missing
./make_book_outputs.sh --list 3       # show which notebooks Chapter 3 would run
```

Each notebook runs as a script in a temporary directory. Its install commands are skipped (that is what `--setup` is for), and its log goes to `book_outputs/logs/`.

Python notebooks and Python scripts (Figures 9.1 and 9.2 come from the simulation `PM4/dml_illustration_sim.py`) run with IPython (`make_book_outputs.sh`: `ipython` on the PATH or `IPYTHON`; `make_book_outputs.py`: the Python that runs it). The simulation needs numpy, scikit-learn, matplotlib, joblib and threadpoolctl (`pip install numpy scikit-learn matplotlib`). The R notebooks with neural networks (Chapters 8 and 9) set up Python with TensorFlow themselves (through reticulate) on their first run.

### Windows

`make_book_outputs.py` does the same as `make_book_outputs.sh`, with the same options:

```bat
python make_book_outputs.py --setup
python make_book_outputs.py -j 4
```

You need:
- **R 4.2 or newer** from https://cran.r-project.org (the default installation is fine). If `Rscript` is not on the PATH, the script uses the newest R in `C:\Program Files\R`; otherwise set `RSCRIPT` to the path of `Rscript.exe`.
- **Python 3**, e.g. from https://www.python.org (use `py` instead of `python` if only the Python launcher is on the PATH).

`--setup` installs the R packages into your personal R library (it creates it if needed), so no administrator rights are needed.

## Layout

```
book_outputs/
  index.csv            book item -> output file -> notebook (also tells the script what to run)
  ch01/table_1_1.csv   one file per table
  ch02/numbers.csv     numbers quoted in the text of a chapter
  ch04/figure_4_1.png  figures as PNG (300 dpi) and PDF
```

Tables and numbers are rounded to the decimals printed in the book, so they can be compared with it directly.

## Not generated 

| Chapter | Items | Why |
|---|---|---|
| 0 | Figures 0.1–0.5 | introduction examples; no code in this repository |
| 1 | Figures 1.1, 1.3 | portraits and illustrations |
| 1 | Figure 1.2 | illustration of polynomial approximation; no code in this repository |
| 2 | Figure 2.1, Table 2.1 | photo; FDA briefing data |
| 2 | Figures 2.2, 2.3 | causal diagrams |
| 3 | Figures 3.1, 3.2, 3.6 | illustrations |
| 3 | Figures 3.3–3.5 | coefficient plots for Example 3.1.1; no code in this repository |
| 5–7 | all figures | illustrations and causal diagrams |
| 8 | Figures 8.1–8.5, 8.10, 8.11, 8.13 | illustrations; no code in this repository |
| 8 | Table 8.2, column "Weight OLS" | not reproducible: the least squares stacking weights react strongly to tiny changes in the predictions (they are highly correlated); the Lasso weights are generated |
| 8 | p. 216, H2O AutoML test R² 0.287 | not reproducible: AutoML runs with a time budget (`max_runtime_secs = 100`), so the result depends on the machine |
| 9 | Figure 9.3 | table illustration |
| 9 | Figures 9.4–9.7 | causal diagrams |
| 10 | Figures 10.1–10.5, 10.7–10.14 | causal diagrams |
| 11 | Figure 11.1 | causal diagram |

## Adding a chapter

1. Add a save cell after each cell that produces a book item (same style as the existing ones).
2. Add one row per item to `book_outputs/index.csv`; separate several files of one item with `;`.
3. Run `./make_book_outputs.sh <chapter>` (or `python make_book_outputs.py <chapter>`) and compare the files with the book.
