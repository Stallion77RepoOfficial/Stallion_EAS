# Native halves of sbin_tool.py and train_binpack_v2.py.
CXX := $(if $(shell command -v clang++),clang++,g++)
CXXFLAGS := -O3 -std=c++23 -Wall -Wextra -shared -fPIC -pthread
ENGINE := $(wildcard ../engine/src/*.h)
LIBRARIES := libstallion_sbin.so libbinpack_loader.so

.PHONY: all clean package truba
all: $(LIBRARIES)

libstallion_sbin.so: sbin.cpp
libbinpack_loader.so: binpack_loader.cpp $(wildcard third_party/binpack/*.h)
libbinpack_loader.so: CXXFLAGS += -isystem third_party/binpack

# Built under a temporary name, so a running process never sees half a library.
$(LIBRARIES): csr.h Makefile $(ENGINE)
	$(CXX) $(CXXFLAGS) $(filter %.cpp,$^) -o $@.$$$$ && mv -f $@.$$$$ $@

# Everything that linux_setup.sh needs on another machine.
package:
	mkdir -p runs
	cd ../.. && COPYFILE_DISABLE=1 tar -czf "$(CURDIR)/runs/stallion-linux.tar.gz" --exclude .DS_Store --exclude __pycache__ \
	  --exclude '*/engine/stallion_eas_*' --exclude '*.lock' $(addprefix $(notdir $(abspath ..))/,engine \
	  $(addprefix training/,$(wildcard *.py *.cpp *.h *.sh *.epd *.json) requirements.txt README.md Makefile \
	  $(filter-out assets/pgn-extract,$(wildcard assets/*)) third_party $(filter-out suite/data,$(wildcard suite/*))))

# runs/stallion.sif, which truba.slurm runs; needs Docker.
truba: package
	docker build --platform linux/amd64 --target stallion -t stallion-truba -f truba.Dockerfile runs
	docker build --target apptainer -t stallion-apptainer -f truba.Dockerfile runs
	docker save stallion-truba -o runs/stallion-truba.tar
	docker run --rm --privileged -v "$(CURDIR)/runs:/runs" stallion-apptainer \
	  apptainer build --force --arch amd64 /runs/stallion.sif docker-archive:/runs/stallion-truba.tar
	rm runs/stallion-truba.tar

clean:
	rm -f $(LIBRARIES)
