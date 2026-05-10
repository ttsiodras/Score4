DIRS:=

GPP_EXISTS=$(shell which g++)
ifneq ($(GPP_EXISTS),)
DIRS:=$(DIRS) C++
endif

GCC_EXISTS=$(shell which gcc)
ifneq ($(GCC_EXISTS),)
DIRS:=$(DIRS) C
endif

FPC_EXISTS=$(shell which fpc)
ifneq ($(GCC_EXISTS),)
DIRS:=$(DIRS) FreePascal
endif

DMD_EXISTS=$(shell which dmd)
ifneq ($(DMD_EXISTS),)
DIRS:=$(DIRS) D
endif

SBCL_EXISTS=$(shell which sbcl)
#CMUCL_EXISTS=$(shell which cmucl)
ifneq ($(SBCL_EXISTS),)
#ifneq ($(CMUCL_EXISTS),)
DIRS:=$(DIRS) Lisp
#endif
endif

RUSTC_EXISTS=$(shell which rustc)
ifneq ($(RUSTC_EXISTS),)
DIRS:=$(DIRS) Rust
endif

JAVA_EXISTS=$(shell which java)
JAVAC_EXISTS=$(shell which javac)
ifneq ($(JAVA_EXISTS),)
ifneq ($(JAVAC_EXISTS),)
DIRS:=$(DIRS) Java
endif
endif

OCAMLOPT_EXISTS=$(shell which ocamlopt)
ifneq ($(OCAMLOPT_EXISTS),)
DIRS:=$(DIRS) OCaml
endif

GO_EXISTS=$(shell which go)
ifneq ($(GO_EXISTS),)
DIRS:=$(DIRS) Go
endif

MONO_EXISTS=$(shell which mono)
MCS_EXISTS=$(shell which mcs)
ifneq ($(MONO_EXISTS),)
ifneq ($(MCS_EXISTS),)
DIRS:=$(DIRS) "C\#"
endif
endif

FSHARP_EXISTS=$(shell which fsharpc)
ifneq ($(MONO_EXISTS),)
ifneq ($(FSHARP_EXISTS),)
DIRS:=$(DIRS) "F\#"
endif
endif

# Add this for Python
#DIRS:=$(DIRS) Python
PYTHON_EXISTS=$(shell which python)
ifneq ($(GCC_EXISTS),)
DIRS:=$(DIRS) Python
endif

UNAME:=$(shell uname)

all:
	@echo Use:
	@echo 
	@echo "    make play"
	@echo "        to play a graphics game of score4 (via PyGame)"
	@echo 
	@echo "    make playSimple"
	@echo "        to play a console game of score4"
	@echo 
	@echo "    make benchmark"
	@echo "        to benchmark implementations (C/C++/Java/OCaml/Lisp/F#/C#/FPC)"
	@echo 
	@echo "    make testbench_record RUNS=10"
	@echo "        to build the testsystem and record 10 games for testing"
	@echo 
	@echo "    make testbench_test DUT=C/score4"
	@echo "        to run the testsystem against C/score4 executable"
	@echo 

play:
ifeq (${UNAME}, Darwin)
	make -C C++ && arch -i386 python ./interfaces/driverGUI.py
else
	make -C C++ && ./interfaces/driverGUI.py
endif

playSimple:
	make -C C++ && ./interfaces/driver.py

benchmark:
	@for f in ${DIRS} ; do make -C "$$f" ; done
	@echo ======================
	@echo = Running benchmarks =
	@echo ======================
	@for f in ${DIRS} ; do make -s -C "$$f" test 2>&1 ; done

clean:
	for f in ${DIRS} ; do make -C "$$f" clean ; done
	@make -C testbench clean

testbench_test:
	@if [ -z "$(FPC_EXISTS)" ]; then \
		echo "Error: FreePascal (fpc) not found. Cannot run testbench test."; \
		exit 1; \
	elif [ ! -f testbench/c_record.txt ]; then \
		echo "File testbench/c_record.txt not found. Run 'make testbench_record' first."; \
		exit 1; \
	else \
		echo "Building C implementation first..."; \
		make -C C all; \
		echo "Running testbench test..."; \
		make -C testbench test DUT=$(DUT); \
	fi


testbench_record:
ifeq ($(FPC_EXISTS),)
	@echo "Error: FreePascal (fpc) not found. Cannot run testbench record."
	@exit 1
else
	@echo "Running testbench record..."
	@make -C C all
	@make -C testbench record RUNS=$(RUNS)
endif


