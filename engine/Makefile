# make [mac|linux|windows|android|all|asan|clean], by default for this computer.
HOST := $(if $(filter Darwin,$(shell uname -s)),mac,linux)
PLATFORMS := mac linux windows android
.DEFAULT_GOAL := $(HOST)
.PHONY: $(PLATFORMS) all asan clean

$(PLATFORMS):
	$(MAKE) -f Makefile.$@

all: $(PLATFORMS)

asan:
	$(MAKE) -f Makefile.$(HOST) asan

clean:
	rm -rf $(foreach p,$(PLATFORMS),stallion_eas_$(p) stallion_eas_$(p)_asan stallion_eas_$(p)_asan.dSYM) \
	  stallion_eas_windows.exe stallion_eas_windows_asan.exe
