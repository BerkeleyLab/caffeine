Caffeine
========

**CoArray Fortran Framework of Efficient Interfaces to Network Environments**

Caffeine is a parallel runtime library that supports Fortran compilers by
providing a portable implementation of the Fortran multi-image features on
shared- and distributed-memory POSIX platforms. Caffeine is the first
implementation of the Parallel Runtime Interface for Fortran
([PRIF](#citing-prif-please-use-the-following-publication)),
a compiler-independent runtime library interface that isolates the Fortran
compiler from details of the communication stack.
Caffeine currently implements communication operations using the
[GASNet-EX] exascale-ready networking library.
The Caffeine team anticipates collaborating on separate alternative
PRIF implementations using other communication substrates such as the Message
Passing Interface ([MPI]).

![Caffeine system stack diagram](https://github.com/BerkeleyLab/caffeine/wiki/img/caffeine-stack.gif)

Statement of need
-----------------

The Fortran programming language standard added features supporting
single-program, multiple-data (SPMD) parallel programming and loop
parallelism beginning with Fortran 2008.  In Fortran, SPMD programming
involves the creation of a fixed number of images (instances) of a
program that execute asynchronously in shared or distributed memory, except
where a program uses specific synchronization mechanisms.  Fortran's
coarray feature provides distributed data structures that offer a subscripted,
multidimensional array notation defining a partitioned global address space
(PGAS). One image can use a coindexed notation to perform one-sided access
of coarray data associated with another image.

Fortran 2018 greatly expanded this feature set to include concepts such as
teams (groupings) of images, events (counting semaphores), collective
subroutines and failed-image detection (fault tolerance). Fortran 2023 provided
additional, minor multi-image extensions, including notified remote data access.

Several popular Fortran compilers, including [LLVM Flang](https://flang.llvm.org/docs/FortranStandardsSupport.html)
and [LFortran](https://github.com/lfortran/lfortran), currently
lack complete support for multi-image parallel execution. These features are a mandatory
part of Fortran, and thus are an important part of reaching full compliance with
the 2008, 2018, or 2023 revisions of the Fortran standard.
Starting in release 22, the LLVM Flang compiler adds experimental support for a
[meaningful subset](https://flang.llvm.org/docs/FortranStandardsSupport.html#fortran-2018)
of multi-image Fortran features using PRIF and Caffeine. 
For more details, see [LLVM-HPC2025 paper](#Additional-Publications) below.

Caffeine provides a portable, high-performance and open-source parallel
runtime library that compilers can target in code generation as part of
their solution to support Fortran's multi-image parallel features.

Prerequisites & Dependencies
-------------
Caffeine supports recent versions of Linux and macOS, running on x86\_64 (amd64) or ARM64 (aarch64) architectures.
Other architectures and POSIX-like environments may also work, but are not regularly tested.

### Build prerequisites

The `install.sh` script uses the following packages to build Caffeine:
* Fortran and C compilers. We [regularly test](https://github.com/BerkeleyLab/caffeine/actions?query=branch%3Amain) with:
   - LLVM Flang versions 19 or newer,
   - GNU Fortran versions 13 or newer, and
   - LFortran versions 0.64 or newer
* [`fpm`](https://github.com/fortran-lang/fpm), the Fortran package manager (optional)
  * -*or*- [`cmake`](https://cmake.org/)
* [pkg-config](https://www.freedesktop.org/wiki/Software/pkg-config/)
* [GNU make](https://www.gnu.org/software/make/)
* [git](https://git-scm.com)
* [curl](https://curl.se)

The `install.sh` script will invoke these if found in the user's `PATH`.
If not present, the script will ask permission to use [Homebrew](https://brew.sh) to install the relevant package
or, in some cases, ask the user to install the package.

### Build dependencies

Caffeine also depends on the following packages that will be automatically installed as part
of the build process.

* [GASNet-EX] : exascale networking middleware, providing communication services
* [assert](https://go.lbl.gov/assert) : Fortran assertion package, enforces invariants in debug mode
* [julienne](https://go.lbl.gov/julienne) : Fortran test infrastructure (only for unit tests)

Caffeine leverages the following non-parallel features of Fortran to simplify the writing of a portable, compact runtime-library that supports Fortran's parallel features:

| Feature                                   | Introduced in |
|-------------------------------------------|---------------|
| The `iso_c_binding` module                | Fortran 2003  |
| The `contiguous` attribute                | Fortran 2008  |
| Submodule support [1]                     | Fortran 2008  |
| The `ISO_Fortran_binding.h` C header file | Fortran 2018  |
| Assumed-type dummy arguments: `type(*)`   | Fortran 2018  |
| Assumed-rank dummy arguments: `array(..)` | Fortran 2018  |


[1] This feature simplifies development but is not essential to the package

Download, build, and run an example
-----------------------------------
Here is an outline of the basic commands used to build Caffeine and run an example:

```
git clone https://github.com/BerkeleyLab/caffeine.git
cd caffeine
env FC=<Fortran-compiler> CC=<C-compiler> CXX=<C++-compiler> ./install.sh <options>
env CAF_IMAGES=8 ./run-fpm.sh run --example hello
```

If you prefer not to use FPM, you can instead opt to use CMake with `install.sh --enable-cmake`, eg:
```
env FC=<Fortran-compiler> CC=<C-compiler> CXX=<C++-compiler> ./install.sh --enable-cmake <options>
make -C app prif
```

If `$FC` or `$CC` are unset, then `install.sh` will look for LLVM-based compilers in
the `PATH`, and failing that, offer to install such compilers using Homebrew.

The selected compilers MUST be "compatible": for the best experience you are
HIGHLY recommended to specify the language frontends provided by a single version
of a given compiler suite installation. The C++ compiler is optional for
single-node deployments (and can be disabled using command-line option `--without-cxx`), 
but C++ is required for some network backends.

*Note for macOS/Homebrew users*: Homebrew may be used to install
[LLVM flang](https://formulae.brew.sh/formula/flang) for use with Caffeine, however
by default Homebrew will not replace the incompatible Apple-provided `clang` in your `PATH`.
Such users are recommended to use Homebrew's matching LLVM C/C++ compilers
(usually installed in `/opt/homebrew/opt/llvm/bin`)
to ensure that a matching set of LLVM compilers are used. 

The `install.sh` recognizes a number of command-line options and environment variables to
customize behavior for your system. See the output of `./install.sh --help` for full documentation,
including options for how to build for a distributed-memory platform or with thread-safety.


Example Usage
-------------
The Caffeine parallel runtime is intended as an embedded compilation target
library, to provide multi-image parallel runtime support to a Fortran compiler.
As such, real usage of Caffeine is specific to the host Fortran compiler, and
one should consult compiler-provided documentation regarding the use of Caffeine
to back multi-image features.

## Native multi-image feature test

Caffeine includes a broad "smoke test" of multi-image Fortran features.
When Caffeine was installed using a PRIF-compatible Fortran compiler (currently
LLVM Flang 22+ or LFortran 0.64+) the following command will invoke this smoke
test using FPM:
```bash
env CAF_IMAGES=8 ./run-fpm.sh run
```
Alternatively without use of FPM:
```bash
make -C app prif
```

This test will exercise the available PRIF feature set of the compiler version
detected at install time.

## Building your own multi-image programs

The Caffeine installs an experimental compiler wrapper script in `$prefix/bin/caf`
that makes it easier to use Caffeine with a PRIF-compatible Fortran compiler.
`caf` is a compiler wrapper that is intended as a drop-in replacement for your
Fortran compiler. It appends the flags necessary to compile/link multi-image
(coarray) Fortran programs with the Caffeine runtime support library.
Most arguments are passed through without change to the Fortran compiler.

For example, assuming `$prefix` is your Caffeine install prefix:
```bash
echo "program foo; print *, THIS_IMAGE(), NUM_IMAGES(); end" > program.F90
$prefix/bin/caf program.F90 -o a.out
```

See `caf --help` for more detailed usage information.
Note the availability of particular multi-image features is compiler-dependent, 
please consult your Fortran compiler documentation for more details.

## Library usage example

We provide an [example hello world program](example/hello.F90), 
written in Fortran, simulating the PRIF calls that a theoretical
source-to-source Fortran compiler might generate for a simple program written
using Fortran's multi-image features to print a message from each image.

Run tests
---------

After installation, one can optionally issue the following command to run
Caffeine's correctness unit tests to exercise the PRIF subroutines (requires FPM):

```
./run-fpm.sh test
```

Note that some unit tests are conditionally skipped based on platform and configuration details.

Recognized Environment Variables
--------------------------------

The following environment variables control the execution of the `fpm`-driven Caffeine unit test suite:

* `CAF_IMAGES`: integer that indicates the number of images to run
* `SUBJOB_PREFIX`: command prefix to use for recursive `fpm` invocations in the test suite. 
   Set `SUBJOB_PREFIX=skip` to disable such invocations (recommended for distributed-memory systems).

The following environment variables control the behavior of the Caffeine library:

* `CAF_HEAP_SIZE=128MB`: set the size of the shared-memory heap used for coarray storage, defaults to 128 MiB
* `CAF_COMP_FRAC=0.10`: set the fraction of the shared-memory heap reserved for non-symmetric allocation, defaults to 10%

Caffeine is built atop the [GASNet-EX] exascale networking middleware, which has its own
set of environment variable knobs to control network-level behavior. 
Here are *a few* of the most useful GASNet knobs:

* `GASNET_VERBOSEENV=1`: enable console output of all the envvar settings affecting GASNet operation
* `GASNET_SPAWN_VERBOSE=1`: enable verbose console output of parallel job-spawning steps
* `GASNET_BACKTRACE=1`: enable automatic backtrace upon fatal errors
* `GASNET_SSH_SERVERS="host1 host2"`: space-deliminted list of hostnames for distributed-memory job launch using the ssh-spawner

See [GASNet documentation](https://gasnet.lbl.gov/dist-ex/README) for full details on all settings.

Troubleshooting
---------------

The Caffeine `./install.sh` script defaults to building the library in an optimized production mode,
which is generally suitable for end users and should be preferred for any performance-oriented runs.

If you're developing compiler transformations targeting PRIF, or if you encounter a correctness 
problem at runtime, then its **highly** recommended to instead build Caffeine in debug mode:
```
./install.sh --enable-debug
```
The `--enable-debug` flag disables compiler optimization and enables thousands
of correctness checks system-wide. This includes sanity checking of PRIF subroutine
arguments, and often provides an automated diagnosis that can pinpoint the problem.

PRIF Implementation Status
--------------------------

### Caffeine is an implementation of the [Parallel Runtime Interface for Fortran (PRIF)](#citing-prif-please-use-the-following-publication)

<img src="https://github.com/BerkeleyLab/prif-pubs/raw/main/img/PRIF-logo.gif" width="45%" align=top> <img src="https://github.com/BerkeleyLab/caffeine/wiki/img/prif-stack.gif" width="45%">

For details on the PRIF features that are implemented, please see the [Implementation Status doc](docs/implementation-status.md).

Publications
------------

### Citing Caffeine? Please use the following publication:

Damian Rouson, Dan Bonachea.   
"[**Caffeine: CoArray Fortran Framework of Efficient Interfaces to Network Environments**](https://github.com/BerkeleyLab/caffeine/wiki/pubs/Caffeine_for_LLVM-2022.pdf)",     
Proceedings of the [Eighth Annual Workshop on the LLVM Compiler Infrastructure in HPC (LLVM-HPC2022)](https://web.archive.org/web/20230605003029/https://llvm-hpc-2022-workshop.github.io/), November 2022.    
Paper: <https://doi.org/10.25344/S4459B>     
[Talk Slides](https://github.com/BerkeleyLab/caffeine/wiki/pubs/Caffeine_for_LLVM-2022-Slides.pdf)

### Citing PRIF? Please use the following publication:

Dan Bonachea, Katherine Rasmussen, Brad Richardson, Damian Rouson.    
"[**Parallel Runtime Interface for Fortran (PRIF): A Multi-Image Solution for LLVM Flang**](https://github.com/BerkeleyLab/caffeine/wiki/pubs/LLVM-HPC24_PRIF.pdf)",     
Proceedings of the [Tenth Annual Workshop on the LLVM Compiler Infrastructure in HPC (LLVM-HPC2024)](https://web.archive.org/web/20241006163246/https://llvm-hpc-2024-workshop.github.io/), November 2024.    
Paper: <https://doi.org/10.25344/S4N017>    
[Talk Slides](https://github.com/BerkeleyLab/caffeine/wiki/pubs/LLVM-HPC24_PRIF_Slides.pdf)

### PRIF Specification:

PRIF Committee.    
"[**Parallel Runtime Interface for Fortran (PRIF) Specification, Revision 0.9**](https://github.com/BerkeleyLab/caffeine/wiki/pubs/PRIF_0.9.pdf)",     
Lawrence Berkeley National Laboratory Technical Report (LBNL-2001783), Dec 2026.    
<https://doi.org/10.25344/S4PS37>

### Additional Publications:

Dan Bonachea, Katherine Rasmussen, Damian Rouson, Jean-Didier Pailleux, Etienne Renault, Brad Richardson.    
"[**Lowering and Runtime Support for Fortran's Multi-Image Parallel Features using LLVM Flang, PRIF, and Caffeine**](https://github.com/BerkeleyLab/caffeine/wiki/pubs/LLVM-HPC25_FlangPRIFCaffeine.pdf)",    
Proceedings of the [Eleventh Annual Workshop on the LLVM Compiler Infrastructure in HPC (LLVM-HPC2025)](https://llvm-in-hpc-workshop.github.io/LLVM-HPC-2025-Workshop.github.io/), November 2025.    
Paper: <https://doi.org/10.25344/S4G883>    
[Talk Slides](https://github.com/BerkeleyLab/caffeine/wiki/pubs/LLVM-HPC25_FlangPRIFCaffeine_Slides.pdf)

Funding
-------
The Computer Languages and Systems Software ([CLaSS]) Group at [Berkeley Lab] has developed Caffeine 
on funding from the Exascale Computing Project ([ECP](https://www.exascaleproject.org)) 
and the Stewardship for Programming Systems and Tools ([S4PST](https://s4pst.org)) project,
part of the Consortium for the Advancement of Scientific Software ([CASS](https://cass.community/)).

Support and Licensing
---------------------
See [CONTRIBUTING.md](CONTRIBUTING.md) for guidelines on reporting defects, feature requests and contributing to Caffeine.

See [LICENSE.txt](LICENSE.txt) for usage terms and conditions.

[GASNet-EX]: https://gasnet.lbl.gov
[CLaSS]: https://go.lbl.gov/class
[Berkeley Lab]: https://lbl.gov
[MPI]: https://www.mpi-forum.org
