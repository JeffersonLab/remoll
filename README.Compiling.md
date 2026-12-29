# Compiling the code

There are two ways to get Geant4 and ROOT for compiling remoll:
- [with conda packages](#compiling-with-conda-recommended), recommended for a personal computer,
- [with your own Geant4 and ROOT](#compiling-with-your-own-geant4-and-root), for example on a computing cluster.

## Compiling with conda (recommended)

The [conda-forge](https://conda-forge.org) packages provide Geant4, ROOT, and the compilers, so you do not have to compile them yourself. You need at least 10 GB of free disk space.

### Prepare your computer

**Linux** (64-bit Intel or AMD): install `git` and `curl`. On Ubuntu:
```
sudo apt update
sudo apt install -y git curl
```

**macOS** (Apple silicon or Intel): install the Apple command line tools:
```
xcode-select --install
```
The graphical (Qt) interface needs macOS 14 or later. On macOS 13, conda-forge provides Geant4 without Qt.

**Windows** (Windows 11, or Windows 10 version 2004 or later): remoll does not run natively on Windows, but it can run in Ubuntu through the [Windows Subsystem for Linux](https://learn.microsoft.com/en-us/windows/wsl/install). In PowerShell, as administrator:
```
wsl --install -d Ubuntu-24.04
```
Restart the computer, open Ubuntu from the Start menu, and follow the Linux instructions there. Keep remoll in your Ubuntu home directory (`~`), not under `/mnt/c`, where compiling is much slower.

### Install the dependencies

Install micromamba (skip this if you already have it), and then **open a new terminal**:
```
"${SHELL}" <(curl -L https://micro.mamba.pm/install.sh)
```

Create the environment and activate it:
```
micromamba create -n remoll -c conda-forge "geant4=11.4" "root>=6.36" \
    cmake make cxx-compiler libboost-devel libvulkan-headers "hdf5=*=nompi*"
micromamba activate remoll
```

### Download and compile remoll

```
git clone -b develop https://github.com/JeffersonLab/remoll.git
cd remoll
cmake -B build -S . -DCMAKE_PREFIX_PATH=$CONDA_PREFIX -DCMAKE_INSTALL_PREFIX=$PWD/install
cmake --build build -j4 --target install
```

### Test the installation

From the `remoll` directory, run 100 events in batch mode:
```
build/remoll macros/runexample.mac
```
This writes `remollout.root`, which you can open with `build/reroot remollout.root`. To start the graphical interface, run `build/remoll` without a macro.

In every new terminal, run `micromamba activate remoll` before you use or compile remoll.

### Troubleshooting

CMake remembers earlier settings. After you fix a problem with the environment, delete the `build` directory and run both `cmake` commands again.

- `Could NOT find ZLIB: Found unsuitable version`: CMake found the system libraries. Include `-DCMAKE_PREFIX_PATH=$CONDA_PREFIX`.
- `Could NOT find MPI (missing: MPI_C_FOUND C)`: conda installed a version of HDF5 that needs MPI, which remoll does not use. Run `micromamba install -n remoll -c conda-forge "hdf5=*=nompi*"`.
- `'bits/timesize.h' file not found`, followed by a `rootcling` crash: CMake found the system Vulkan headers and added `/usr/include` to the build. Run `micromamba install -n remoll -c conda-forge libvulkan-headers`.

### Using a specific Geant4 version

conda-forge does not have every Geant4 version. For example, it has 11.2.2 and 11.4.1, but not 11.2.1 or 11.4.0. To list the available versions:
```
micromamba search -c conda-forge geant4
```
Other versions are available on Linux in the [LCG releases](https://lcginfo.cern.ch) on CVMFS, which are also used to test remoll.

## Compiling with your own Geant4 and ROOT

### Requirements

* git
* cmake >= 3.8
* Geant4 >= 4.10.00 (>= 4.10.06 recommended)
* ROOT >= 6.0.0
* python
* boost (optional)

### Quickstart screencast

[![asciicast](https://asciinema.org/a/220728.svg)](https://asciinema.org/a/220728)

### Downloading the source code

To download the code, either download the source code for a recent [release](https://github.com/JeffersonLab/remoll/releases) or use git to clone this source code repository:
```
git clone https://github.com/JeffersonLab/remoll
```
You can optionally specify a directory name to clone into:
```
git clone https://github.com/JeffersonLab/remoll directory_name
```

### Compilation

To build, create the directory you would like to build in, say `build`:
```
mkdir build
cd build
cmake ..
make
make install
```

## Magnetic field maps

Magnetic field maps are required to run the simulations and will be downloaded automatically during the cmake step above. If for some reason you must download the field maps by hand, they are available for download on the [Hall A](http://hallaweb.jlab.org/12GeV/Moller/downloads/remoll/) page.

## Running simulations with the compiled code

You can run simulations from any location provided the following conditions are satisfied:
- the `remoll` executable is in the PATH,
- the `libremoll.so` library is in the LD_LIBRARY_PATH,
- the graphical user interface and visualization macros are accessible from the current directory.

If you are in the directory into which you cloned the source code repository, you can run the simulation as `build/remoll`.

If you have run `make install` and `remoll` is now installed in a directory in your PATH, you can run the simulation in batch mode from any directory.
