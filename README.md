# Genre Matters: How Text Types Interact with Decoding Strategies and Lexical Predictors in Shaping Reading Behavior

This repository contains the code to reproduce the experiments of the paper "Genre Matters: How Text Types Interact with Decoding Strategies and Lexical Predictors in Shaping Reading Behavior". 

## Download the data and set path names

* download the EMTeC eye-tracking data via [https://github.com/DiLi-Lab/EMTeC](https://github.com/DiLi-Lab/EMTeC) with the `get_et_data.py` script
* make sure the eye-tracking data files are in a directory called `data`:
```
├── data
    ├── stimuli.csv
    ├── reading_measures_corrected.csv
```

## Run the analyses

Our analyses are implemented in R:


Run the analysis script:
```bash
Rscript src/analyses.R
```

To run the BoxCox analysis, run:
```bash
Rscript src/boxcox_analysis.R 
```


## Citation

```bibtex
@inproceedings{bolliger2025genrematters,
    author = {Bolliger, Lena S. and J{\"a}ger, Lena A.},
    title = {Genre Matters: How Text Types Interact with Decoding Strategies and Lexical Predictors in Shaping Reading Behavior},
    booktitle={The 2025 Conference on Empirical Methods in Natural Language Processing (EMNLP)},
    year={2025},
    publisher = {Association for Computational Linguistics},
}
```