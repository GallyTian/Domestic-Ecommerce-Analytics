# Domestic E-commerce Analytics — Makefile
RSCRIPT := Rscript

.PHONY: all analysis clean

all: analysis

analysis:
	$(RSCRIPT) analysis.R

clean:
	rm -f  output/figures/*.png
	rm -f  output/tables/*.csv
