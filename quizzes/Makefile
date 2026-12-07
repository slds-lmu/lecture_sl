# Quiz sources: <unit>/<unit>.yml (edit these, never edit in Particify directly)
# Generated:    <unit>/<unit>-particify.csv (import into Particify), <unit>/<unit>-solutions.md

SOURCES   := $(wildcard */*.yml)
PARTICIFY := $(SOURCES:.yml=-particify.csv)
SOLUTIONS := $(SOURCES:.yml=-solutions.md)

.PHONY: all clean help

all: $(PARTICIFY) $(SOLUTIONS)

%-particify.csv %-solutions.md: %.yml quiz.R
	Rscript quiz.R build $<

clean:
	rm -f $(PARTICIFY) $(SOLUTIONS)

help:
	@echo "make        build Particify import files and solution sheets for all units"
	@echo "make clean  remove generated files"
	@echo "Import a Particify export once: Rscript quiz.R import <export.csv> <unit>/<unit>.yml"
