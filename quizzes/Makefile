# Quiz sources: <unit>/<unit>.yml (edit these, never edit in Particify directly)
# Generated:    <unit>/<unit>-solutions.md (solution sheet per chapter)
#               sessions/<semester>/<nn-session>-particify.csv (import into Particify; one per
#               session, from the semester plan schedule-<semester>.yml)
# <unit> is the chapter name, its folder in slides/ without the number, e.g. regularization
# (slides/05-regularization)

SOURCES   := $(wildcard */*.yml)
SOLUTIONS := $(SOURCES:.yml=-solutions.md)
SCHEDULES := $(wildcard schedule-*.yml)

.PHONY: all sessions import new coverage clean help

all: $(SOLUTIONS) sessions

%-solutions.md: %.yml quiz.R
	Rscript quiz.R build $<

# split all units into lecture sessions, one folder per semester plan (always rerun, it is fast)
sessions: $(SOURCES) $(SCHEDULES) quiz.R
	@for s in $(SCHEDULES); do echo "Rscript quiz.R sessions $$s"; Rscript quiz.R sessions $$s || exit 1; done

# one-off: Particify export -> YAML skeleton (never overwrites an existing YAML)
import:
	@test -n "$(EXPORT)" -a -n "$(UNIT)" || { echo "Usage: make import EXPORT=<export.csv> UNIT=<chapter>"; exit 1; }
	Rscript quiz.R import "$(EXPORT)" $(UNIT)/$(UNIT).yml
	@$(MAKE) --no-print-directory $(UNIT)/$(UNIT)-solutions.md

# empty template for a new unit (never overwrites an existing YAML)
new:
	@test -n "$(UNIT)" || { echo "Usage: make new UNIT=<chapter>"; exit 1; }
	Rscript quiz.R new $(UNIT)/$(UNIT).yml

# slide references per chunk of a chapter
coverage:
	@test -n "$(UNIT)" || { echo "Usage: make coverage UNIT=<chapter>"; exit 1; }
	@Rscript quiz.R coverage $(UNIT)/$(UNIT).yml

clean:
	rm -f $(SOLUTIONS) sessions/*/*-particify.csv

help:
	@echo "make                                      build solution sheets and Particify files per session"
	@echo "make -B                                   force rebuild of everything"
	@echo "make sessions                             only (re)build sessions/ from schedule-*.yml"
	@echo "make import EXPORT=<export.csv> UNIT=<chapter>   create <chapter>/<chapter>.yml from a Particify export"
	@echo "make new UNIT=<chapter>                   create an empty template <chapter>/<chapter>.yml"
	@echo "make coverage UNIT=<chapter>              slide references per chunk of a chapter"
	@echo "make clean                                remove generated files"
