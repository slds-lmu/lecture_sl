# Quiz sources: <unit>/<unit>.yml (edit these, never edit in Particify directly)
# Generated:    <unit>/<unit>-particify.csv (import into Particify), <unit>/<unit>-solutions.md
#               sessions/<semester>/<nn-session>-particify.csv (one per lecture session,
#               from the semester plan schedule-<semester>.yml)
# <unit> is the chapter folder name in slides/, e.g. regularization

SOURCES   := $(wildcard */*.yml)
PARTICIFY := $(SOURCES:.yml=-particify.csv)
SOLUTIONS := $(SOURCES:.yml=-solutions.md)
SCHEDULES := $(wildcard schedule-*.yml)

.PHONY: all sessions import new clean help

all: $(PARTICIFY) $(SOLUTIONS) sessions

%-particify.csv %-solutions.md: %.yml quiz.R
	Rscript quiz.R build $<

# split all units into lecture sessions, one folder per semester plan (always rerun, it is fast)
sessions: $(SOURCES) $(SCHEDULES) quiz.R
	@for s in $(SCHEDULES); do echo "Rscript quiz.R sessions $$s"; Rscript quiz.R sessions $$s || exit 1; done

# one-off: Particify export -> YAML skeleton (never overwrites an existing YAML)
import:
	@test -n "$(EXPORT)" -a -n "$(UNIT)" || { echo "Usage: make import EXPORT=<export.csv> UNIT=<chapter>"; exit 1; }
	Rscript quiz.R import "$(EXPORT)" $(UNIT)/$(UNIT).yml
	@$(MAKE) --no-print-directory $(UNIT)/$(UNIT)-particify.csv

# empty template for a new unit (never overwrites an existing YAML)
new:
	@test -n "$(UNIT)" || { echo "Usage: make new UNIT=<chapter>"; exit 1; }
	Rscript quiz.R new $(UNIT)/$(UNIT).yml

clean:
	rm -f $(PARTICIFY) $(SOLUTIONS) sessions/*/*-particify.csv

help:
	@echo "make                                      build Particify import files and solution sheets"
	@echo "make -B                                   force rebuild of everything"
	@echo "make sessions                             only (re)build sessions/ from schedule-*.yml"
	@echo "make import EXPORT=<export.csv> UNIT=<chapter>   create <chapter>/<chapter>.yml from a Particify export"
	@echo "make new UNIT=<chapter>                   create an empty template <chapter>/<chapter>.yml"
	@echo "make clean                                remove generated files"
