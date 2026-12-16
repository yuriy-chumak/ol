# do the `git worktree add ../doc-ru doc-ru` before
D=../doc
$(D)/%.md: %.md
	tools/translate3 system_prompt glossary.txt <$< >$@


all: $(D)/R7RS-DIFFERENCES.md

$(D)/R7RS-DIFFERENCES.md: R7RS-DIFFERENCES.md

$(D)/reference/infix-notation.md: reference/infix-notation.md
