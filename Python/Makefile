SCORE4:=score4

all:	${SCORE4}

include ../Makefile.common

test:	${SCORE4}
	@echo -n 'Benchmarking imperative Python 3 ...'
	@BINARY=./${SCORE4} make -s speedtest

score4:	score4.py
	@echo '#!/bin/sh' > ${SCORE4}
	@echo 'python3 "$(CURDIR)/score4.py" "$$@"' >> ${SCORE4}
	@chmod +x ${SCORE4}

clean:
	rm -f ${SCORE4} *.pyc
	rm -rf __pycache__
