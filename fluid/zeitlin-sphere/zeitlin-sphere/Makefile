# Simple Makefile.  Usage:  make            (build everything)
#                           make test       (build + run all tests)
#                           make HDF5=0     (build without HDF5; binary fallback output)
ifeq ($(origin FC),default)
FC := gfortran
endif
FFLAGS  ?= -ffree-line-length-none -O2 -std=f2008 -Wall -Wextra -fimplicit-none -fcheck=all -g -ffpe-trap=invalid,zero,overflow
LIBS    ?= -llapack -lblas
HDF5    ?= 1
.DEFAULT_GOAL := all
BUILD   ?= build
SRCDIR  := src

SRC_ORDER := precision constants timing lie_algebra matrix_operations spherical_harmonics zeitlin_basis discrete_laplacian zeitlin_model hamiltonian casimirs integrator_types isospectral_integrator rk4_reference configuration step_controller initial_conditions field_reconstruction diagnostics data_output simulation error_analysis
SRC_ORDER += $(EXTRA_SRC)
OBJS := $(addprefix $(BUILD)/,$(addsuffix .o,$(SRC_ORDER)))
# Module dependencies: SRC_ORDER is a topological order, so chain each object to its predecessor.
# Editing a module (e.g. a derived type) then rebuilds everything after it, avoiding stale .mod files.
$(foreach i,$(shell seq 2 $(words $(OBJS))),$(eval $(word $(i),$(OBJS)): $(word $(shell expr $(i) - 1),$(OBJS))))

# ---- optional HDF5 (Fortran bindings).  Disable with  make HDF5=0
HDF5_INC ?= /usr/include/hdf5/serial
HDF5_LIB ?= /usr/lib/x86_64-linux-gnu/hdf5/serial
ifeq ($(HDF5),1)
  ifneq ($(wildcard $(HDF5_INC)/hdf5.mod),)
    CPPFLAGS += -cpp -DZEITLIN_HDF5 -I$(HDF5_INC)
    LIBS += -L$(HDF5_LIB) -lhdf5hl_fortran -lhdf5_fortran -lhdf5_hl -lhdf5
  else
    $(warning HDF5 Fortran modules not found in $(HDF5_INC); building with the binary fallback)
    CPPFLAGS += -cpp
  endif
else
  CPPFLAGS += -cpp
endif

all: $(BUILD)/libzeitlin.a $(BUILD)/zeitlin $(BUILD)/zeitlin_verify $(patsubst tests/%.f90,$(BUILD)/%,$(filter-out tests/test_utils.f90,$(wildcard tests/test_*.f90)))

$(BUILD)/%.o: $(SRCDIR)/%.f90
	@mkdir -p $(BUILD)
	$(FC) $(FFLAGS) -J$(BUILD) -c $< -o $@

$(BUILD)/data_output.o: $(SRCDIR)/data_output.F90 $(BUILD)/diagnostics.o $(BUILD)/configuration.o
	@mkdir -p $(BUILD)
	$(FC) $(FFLAGS) $(CPPFLAGS) -J$(BUILD) -c $< -o $@

$(BUILD)/zeitlin: $(SRCDIR)/main.f90 $(BUILD)/libzeitlin.a
	$(FC) $(FFLAGS) -I$(BUILD) -J$(BUILD) $< $(BUILD)/libzeitlin.a $(LIBS) -o $@

$(BUILD)/zeitlin_verify: $(SRCDIR)/verify_main.f90 $(BUILD)/libzeitlin.a
	$(FC) $(FFLAGS) -I$(BUILD) -J$(BUILD) $< $(BUILD)/libzeitlin.a $(LIBS) -o $@

$(BUILD)/libzeitlin.a: $(OBJS)
	ar rcs $@ $^

$(BUILD)/test_utils.o: tests/test_utils.f90 $(BUILD)/precision.o
	$(FC) $(FFLAGS) -J$(BUILD) -c $< -o $@

$(BUILD)/test_%: tests/test_%.f90 $(BUILD)/libzeitlin.a $(BUILD)/test_utils.o
	$(FC) $(FFLAGS) -I$(BUILD) -J$(BUILD) $< $(BUILD)/test_utils.o $(BUILD)/libzeitlin.a $(LIBS) -o $@

.PHONY: test clean
test: all
	@for t in $(BUILD)/test_*; do if [ -x $$t ] && [ -f $$t ]; then echo ">>> $$t"; $$t || exit 1; fi; done
clean:
	rm -rf $(BUILD)

# ---- convenience targets ----
.PHONY: help verify run-sample run-adaptive-error run-adaptive-reversible \
        run-combinations plot-combinations combinations all-checks clean-output

help:
	@echo "Targets:"
	@echo "  make                  - build all binaries and tests"
	@echo "  make test             - build and run unit/regression tests"
	@echo "  make verify           - run zeitlin_verify (config/verify.toml)"
	@echo "  make run-sample       - run the fixed-step sample config"
	@echo "  make run-adaptive-error     - run adaptive error_control sample"
	@echo "  make run-adaptive-reversible - run adaptive reversible_density sample"
	@echo "  make run-combinations - run all estimator x controller combinations (sequence)"
	@echo "  make plot-combinations - plot the combinations sweep results"
	@echo "  make combinations     - run-combinations + plot-combinations"
	@echo "  make all-checks       - tests + verify + combinations"
	@echo "  make clean            - remove build/"
	@echo "  make clean-output     - remove output/ (keeps build/)"

verify: $(BUILD)/zeitlin_verify
	./$(BUILD)/zeitlin_verify config/verify.toml

run-sample: $(BUILD)/zeitlin
	./$(BUILD)/zeitlin config/sample.toml

run-adaptive-error: $(BUILD)/zeitlin
	./$(BUILD)/zeitlin config/adaptive_error.toml

run-adaptive-reversible: $(BUILD)/zeitlin
	./$(BUILD)/zeitlin config/adaptive_reversible.toml

run-combinations: $(BUILD)/zeitlin
	bash scripts/run_adaptive_combinations.sh config/adaptive_error.toml output/adaptive_combinations

run-combinations-full: $(BUILD)/zeitlin
	QUICK=0 bash scripts/run_adaptive_combinations.sh config/adaptive_error.toml output/adaptive_combinations_full

plot-combinations:
	python3 scripts/plot_adaptive_combinations.py output/adaptive_combinations

plot-combinations-full:
	python3 scripts/plot_adaptive_combinations.py output/adaptive_combinations_full

combinations: run-combinations plot-combinations

combinations-full: run-combinations-full plot-combinations-full

all-checks: test verify combinations
	@echo "ALL CHECKS PASSED"

clean-output:
	rm -rf output
