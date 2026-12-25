FC ?= gfortran
OMP ?= 0
PERF ?= 0

ifeq ($(PERF),1)
FFLAGS ?= -O3 -march=native -Wall -Wextra -fbacktrace -ffree-line-length-none
else
FFLAGS ?= -O2 -Wall -Wextra -fcheck=all -fbacktrace -ffree-line-length-none
endif

TARGET  := bin/vacuum_kerr
MODDIR  := build/mod
PARFILE ?= parameter_files/vacuum_kerr.par
RUN_ENV ?=
RUN_DIR ?= .

HDF5_SHOW  := $(shell h5fc -show)
HDF5_FLAGS := $(wordlist 2,$(words $(HDF5_SHOW)),$(HDF5_SHOW))

FFLAGS += $(filter -I%,$(HDF5_FLAGS))
LDLIBS += $(filter-out -I%,$(HDF5_FLAGS))
ifeq ($(OMP),1)
FFLAGS += -fopenmp
LDLIBS += -fopenmp
endif

SOURCES := \
	helper/kinds_mod.F90 \
	helper/fo_sbp.F90 \
	helper/fo_sat.F90 \
	init/param.F90 \
	init/grid.F90 \
	init/vars.F90 \
	init/fd_weights.F90 \
	helper/cartoon.F90 \
	init/fo_vars.F90 \
	helper/fo_constraints.F90 \
	helper/fo_constraint_damping.F90 \
	init/fo_complete_vars.F90 \
	helper/fo_constraint_fields.F90 \
	helper/excision.F90 \
	helper/fo_curved_sat.F90 \
	helper/fo_normal_system.F90 \
	helper/excision_sat.F90 \
	helper/stencil.F90 \
	helper/geometry.F90 \
	helper/fo_production_normal.F90 \
	helper/equilibrium_1pluslog.F90 \
	helper/eq_schwarzschild_data.F90 \
	helper/eq_kerr_trumpet.F90 \
	helper/eq_kerr_bssn_data.F90 \
	init/init_data.F90 \
	init/stencils.F90 \
	helper/constraints.F90 \
	helper/fd_excision.F90 \
	integrators/sommerfeld.F90 \
	integrators/ko_diss.F90 \
	integrators/bssn_rhs.F90 \
	integrators/fo_rhs.F90 \
	integrators/fo_complete_rhs.F90 \
	helper/horizon.F90 \
	integrators/time_step.F90 \
	helper/output.F90 \
	drivers/vacuum_kerr.F90

.PHONY: all run clean

all: $(TARGET)

$(TARGET): $(SOURCES) | bin $(MODDIR)
	$(FC) $(FFLAGS) -J$(MODDIR) -I$(MODDIR) $(SOURCES) -o $(TARGET) $(LDLIBS)

run: $(TARGET)
	mkdir -p $(RUN_DIR)/output
	cd $(RUN_DIR) && env $(RUN_ENV) $(CURDIR)/$(TARGET) $(CURDIR)/$(PARFILE)

bin $(MODDIR):
	mkdir -p $@

clean:
	rm -rf bin build output *.o *.mod
