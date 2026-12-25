FC      := gfortran
FFLAGS  := -O2 -Wall
TARGET  := program
SRC     := main.F90

PY      := python3
# Higher resolution = sharper structure (override with e.g. make run NX=512)
NX      ?= 256
NFRAMES ?= 150

# Visualization settings
STYLE   ?= dark
DPI     ?= 260
FPS     ?= 24
FORMAT  ?= mp4

# Per-case end times (longer-time defaults)
T_VORTEX ?= 10.0
T_OT     ?= 1.0
T_ROTOR  ?= 0.295
T_BLAST  ?= 0.2

.PHONY: all build run vortex orszag_tang rotor blast viz hero animate gif clean help

all: build run viz animate ## Build, run all cases, generate PNGs, and render animations

build: $(TARGET) ## Compile the solver

$(TARGET): $(SRC)
	$(FC) $(FFLAGS) -o $@ $<

run: vortex orszag_tang rotor blast ## Run all MHD test cases

vortex: $(TARGET) ## Run smooth MHD vortex (exact-error check)
	./$(TARGET) vortex $(NX) $(T_VORTEX) $(NFRAMES)

orszag_tang: $(TARGET) ## Run Orszag-Tang vortex
	./$(TARGET) orszag_tang $(NX) $(T_OT) $(NFRAMES)

rotor: $(TARGET) ## Run MHD rotor
	./$(TARGET) rotor $(NX) $(T_ROTOR) $(NFRAMES)

blast: $(TARGET) ## Run cylindrical MHD blast wave
	./$(TARGET) blast $(NX) $(T_BLAST) $(NFRAMES)

viz: ## Generate high-res PNG panels (+ hero shots) from solution_*.csv files
	$(PY) visualization.py --style $(STYLE) --dpi $(DPI) --hero

hero: ## Generate cinematic single-field hero PNGs
	$(PY) visualization.py --style $(STYLE) --dpi $(DPI) --hero

animate: ## Render MP4 animations from sim_output/<case>/frame_*.vti
	$(PY) visualization.py --animate --style $(STYLE) --fps $(FPS) --format $(FORMAT) --dpi 180

gif: ## Render shareable GIF animations
	$(PY) visualization.py --animate --style $(STYLE) --fps $(FPS) --format gif --dpi 140

clean: ## Remove build artifacts and generated outputs
	rm -f $(TARGET) *.mod *.o
	rm -f solution_*.csv
	rm -rf sim_output

help: ## Show available targets
	@grep -E '^[a-zA-Z_-]+:.*?## ' $(MAKEFILE_LIST) | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-14s %s\n", $$1, $$2}'
	@echo ""
	@echo "  Overrides: NX=512 NFRAMES=200 STYLE=light DPI=300 FPS=30 FORMAT=gif"
