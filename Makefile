.PHONY: install snapshot test analysis-check analysis-replay analysis analysis-selection analysis-sensitivity paper paper-clean

install:
	Rscript --vanilla -e 'dir.create(".Rlib", showWarnings = FALSE); install.packages("renv", lib = ".Rlib")'
	Rscript -e 'renv::restore(prompt = FALSE)'

snapshot:
	Rscript -e 'renv::snapshot(prompt = FALSE, dev = TRUE)'

test:
	Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'

analysis-check:
	Rscript scripts/current_analysis/run.R check

analysis-replay:
	ABS_ANALYSIS_OUTPUT=output/replay Rscript scripts/current_analysis/run.R replay

analysis:
	Rscript scripts/current_analysis/run.R all

analysis-selection:
	Rscript scripts/current_analysis/validate.R upstream
	Rscript scripts/current_analysis/validate.R folds
	Rscript scripts/current_analysis/validate.R future
	Rscript scripts/current_analysis/validate.R summarize

analysis-sensitivity:
	Rscript scripts/current_analysis/run.R sensitivity
	Rscript scripts/current_analysis/run.R summarize

paper:
	cd paper && latexmk -pdf -interaction=nonstopmode -halt-on-error main.tex

paper-clean:
	cd paper && latexmk -c main.tex
