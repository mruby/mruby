<!-- summary: About the Compile -->

# Compile

mruby uses Rake to compile and cross-compile all libraries and
binaries.

## Prerequisites

To compile mruby out of the source code you need the following tools:

- C Compiler (e.g. `gcc` or `clang`)
- Linker (e.g. `gcc` or `clang`)
- Archive utility (e.g. `ar`)
- Ruby 2.7 or later (e.g. `ruby` or `jruby`)

Optional:

- Git (to update mruby source and integrate mrbgems easier)
- C++ compiler (to use mrbgems which include `*.cpp`, `*.cxx`, `*.cc`)

## Build

To compile `mruby` with the default build configuration, just invoke `rake`
inside of the mruby source root. To generate and execute the test tools call
`rake test`. To clean all build files call `rake clean`. To see full command
line on build, call `rake -v`.

You can specify your own configuration file by the `MRUBY_CONFIG` environment
variable (you can use `CONFIG` for shorthand for `MRUBY_CONFIG`). If the path
doesn't exist, `build_config/${MRUBY_CONFIG}.rb` is used. The default
configuration is defined in the `build_config/default.rb` file, or in
`build_config.rb` of the current directory when `rake` runs outside the
source root.

Those build configuration files contain the build configuration of mruby, for
example:

```ruby
MRuby::Build.new do |conf|
  conf.toolchain :gcc
end
```

All tools necessary to compile mruby can be set or modified here.

## Build Configuration

We wish you submit a pull-request to `build_config/PLATFORM.rb`, once you
created a new configuration for a new platform.

Inside the configuration file, the following options can be
configured based on your environment.

### Toolchains

The mruby build system already contains a set of toolchain templates which
configure the build environment for specific compiler infrastructures.
`conf.toolchain` without a name picks one from `CC`, the platform and the
Visual Studio environment.

#### GCC

Toolchain configuration for the GNU C Compiler.

```ruby
conf.toolchain :gcc
```

#### clang

Toolchain configuration for the LLVM C Compiler clang. Mainly equal to the
GCC toolchain.

```ruby
conf.toolchain :clang
```

#### Zig

Toolchain configuration for `zig cc`. Based on the clang toolchain, with `zig`
on the `PATH` or in `ZIG`.

```ruby
conf.toolchain :zig, target: 'aarch64-linux-musl'
```

The `target:` parameter names the triple to compile for; without it the target
is the host.

#### Visual Studio

Toolchain configuration for Visual Studio on Windows. If you use the
[Developer Command Prompt](https://learn.microsoft.com/en-us/visualstudio/ide/reference/command-prompt-powershell),
you normally do not have to specify this manually, since it gets automatically detected by our build process.

```ruby
conf.toolchain :visualcpp
```

#### Android

Toolchain configuration for Android.

```ruby
conf.toolchain :android
```

Requires the Android NDK, found through `ANDROID_NDK_HOME`, the `ndk_home:`
parameter, or common default install locations (including Android Studio's
`<sdk>/ndk/<version>` and Homebrew). The architecture comes from the `arch:`
parameter or `ANDROID_ARCH`, and is `armeabi-v7a` by default.

#### Emscripten

Toolchain configuration for Emscripten. Based on the clang toolchain, with
`emcc`, `em++` and `emar` on the `PATH`.

```ruby
conf.toolchain :emscripten
```

#### WASI

Toolchain configuration for the WASI SDK, 26 or later. Based on the clang
toolchain.

```ruby
conf.toolchain :wasi, target: 'wasm32-wasip1'
```

The SDK is found in `WASI_SDK_PATH`, or `/opt/wasi-sdk`.

#### OpenWrt

Toolchain configuration for the OpenWrt build system. The compilers and
flags come from its `TARGET_CC`, `TARGET_CFLAGS`, `TARGET_CXX`,
`TARGET_CXXFLAGS`, `TARGET_LDFLAGS` and `TARGET_AR` variables.

```ruby
conf.toolchain :openwrt
```

### Binaries

It is possible to select which tools should be compiled during the compilation
process. For example,

- `mruby`
- `mirb`

The configuration are done via `mrbgems`. See `Mrbgems` section.

### File Separator

Some environments require a different file separator character. It is possible to
set the character via `conf.file_separator`.

```ruby
conf.file_separator = '/'
```

### Name of library directory

In some environments, the `libmruby.a` file requires a different directory name than `lib`.
You can be changed to any name by the `conf.libdir_name` accessor.

```ruby
conf.libdir_name = 'lib64'
```

Alternatively, it can be changed via the environment variable `MRUBY_SYSTEM_LIBDIR_NAME` when
the `rake` command is run.

```console
$ export MRUBY_SYSTEM_LIBDIR_NAME=lib64
$ rake clean all
```

NOTES:

- This environment variable `MRUBY_SYSTEM_LIBDIR_NAME` does not affect `MRuby::CrossBuild`.
  In other words, if you want to change it for `MRuby::CrossBuild`, you must set it with `MRuby::CrossBuild#libdir_name=`.
- If you want to switch this environment variable `MRUBY_SYSTEM_LIBDIR_NAME`, you must do `rake clean`.

  A bad usage example is shown below.

  ```console
  $ rake clean all
  $ rake MRUBY_SYSTEM_LIBDIR_NAME=lib64 install
  ```

### C Compiler

Configuration of the C compiler binary, flags and include paths.

```ruby
conf.cc do |cc|
  cc.command = ...
  cc.flags = ...
  cc.include_paths = ...
  cc.defines = ...
  cc.option_include_path = ...
  cc.option_define = ...
  cc.compile_options = ...
end
```

C Compiler has header searcher to detect installed library.

If you need an include path of header file use `search_header_path`:

```ruby
# Searches `iconv.h`.
# If found it will return include path of the header file.
# Otherwise it will return nil.
fail 'iconv.h not found' unless conf.cc.search_header_path 'iconv.h'
```

If you need a full filename of header file use `search_header`:

```ruby
# Searches `iconv.h`.
# If found it will return full path of the header file.
# Otherwise it will return nil.
iconv_h = conf.cc.search_header 'iconv.h'
print "iconv.h found: #{iconv_h}\n"
```

Header searcher uses compiler's `include_paths` by default.
When you are using GCC toolchain (including clang toolchain since its base is gcc toolchain)
it will use compiler specific include paths too. (For example `/usr/local/include`, `/usr/include`)

If you need a special header search paths define a singleton method `header_search_paths` to C compiler:

```ruby
def conf.cc.header_search_paths
  ['/opt/local/include'] + include_paths
end
```

The header searcher checks only that the file exists. To ask the compiler
itself, see the `Compiler checks` section.

### Compiler checks

To ask the compiler whether a header or a function is available, use
`check_header` and `check_func` from a `spec.build_settings` block:

```ruby
spec.build_settings do |spec|
  spec.cc.defines << 'HAVE_SYS_RESOURCE_H' if spec.cc.check_header('sys/resource.h')
  spec.cc.defines << 'HAVE_GETRUSAGE' if spec.cc.check_func('getrusage', header: 'sys/resource.h')
end
```

`check_func` links a test program. Pass `link: spec.linker` to link the
gem's own libraries too, or `link: false` to check the declaration only.

`try_compile` and `try_link` take a source string instead:

```ruby
conf.cc.defines << 'HAVE_BUILTIN_CLZ' if conf.cc.try_compile(<<~SOURCE)
  int mrb_probe(void);
  int mrb_probe(void) { return __builtin_clz(1u); }
SOURCE
```

Answers are cached for the `rake` process. `rake amalgam` embeds the defines
a gem adds to `spec.cc` into the generated `mruby.h`.

### Linker

Configuration of the Linker binary, flags and library paths.

```ruby
conf.linker do |linker|
  linker.command = ...
  linker.flags = ...
  linker.flags_before_libraries = ...
  linker.libraries = ...
  linker.flags_after_libraries = ...
  linker.library_paths = ...
  linker.option_library = ...
  linker.option_library_path = ...
  linker.link_options = ...
end
```

### Archiver

Configuration of the Archiver binary and flags.

```ruby
conf.archiver do |archiver|
  archiver.command = ...
  archiver.archive_options = ...
end
```

### File Extensions

```ruby
conf.exts do |exts|
  exts.object = ...
  exts.executable = ...
  exts.library = ...
end
```

### Preallocated Symbols

Preallocated symbols are always enabled. Symbol IDs used in C source code
(via `MRB_SYM()` etc.) are resolved to compile-time constants during the
build process.

Objects are shared between configs up to the first gem they name differently.
Only `src/symbol.c` follows the whole config (see `doc/guides/symbol.md`).

### Mrbgems

`mruby` comes with the (sort of) packaging system named `mrbgems`. To
specify `gem`, you can use `conf.gem` in the configuration file.

```ruby
# Integrate a bundled Gem you see in `mrbgems` directory
conf.gem :core => 'mruby-something'

# Integrate a Gem from GitHub
conf.gem :github => 'someone/mruby-another'

# Integrate a mruby binary Gem
conf.gem :core => 'mruby-bin-mruby'

# Integrate a interactive mruby binary Gem
conf.gem :core => 'mruby-bin-mirb'

# Integrate GemBox (set of Gems)
conf.gembox "default"

# ... and take one back out of it
conf.gems.delete "mruby-socket"
```

A GemBox is a set of Gems defined in `mrbgems/default.gembox` for example.
It's just a set of `mrbgem` configurations.

#### Removing a Gem

To take a Gem out of a GemBox, call `conf.gems.delete` after the `gembox`
line. An unknown name raises an error. `conf.gems.reject!` takes a block
instead.

A Gem that another Gem depends on is loaded again, with a warning:

```
gem 'mruby-string-ext' can't be removed; mruby-regexp depends on it
```

There is a `RubyGem` (gem for CRuby) named `mgem` that help you to
manage `mrbgems`. Try `gem install mgem`. `mgem` can show you the list
of registered `mrbgems`.

See [doc/guides/mrbgems.md](mrbgems.md) for more option about mrbgems.

### Mrbtest

Configuration Mrbtest build process.

If you want `mrbtest.a` only, You should set `conf.build_mrbtest_lib_only`

```ruby
conf.build_mrbtest_lib_only
```

### Bintest

Tests for mrbgem tools using CRuby.
To have bintests place `*.rb` scripts to `bintest/` directory of mrbgems.
See `mruby-bin-*/bintest/*.rb` if you need examples.
If you want a temporary files use `tempfile` module of CRuby instead of `/tmp/`.

You can enable it with following:

```ruby
conf.enable_bintest
```

### C++ ABI

By default, mruby uses setjmp/longjmp to implement its
exceptions. But it doesn't release C++ stack object
correctly. To support mrbgems written in C++, mruby can be
configured to use C++ exception.

There are two levels of C++ exception handling. The one is
`enable_cxx_exception` that enables C++ exception, but
uses C ABI. The other is `enable_cxx_abi` where all
files are compiled by C++ compiler, except the Prism parser under
`mruby-compiler`, which is a C library and stays on the C compiler. A C++
standard added to `conf.cc.flags` (`-std=c++23`) reaches every C++ file and
is dropped for those C files.

When you mix C++ code, C++ exception would be enabled automatically.
If you need to enable C++ exception explicitly add the following:

```ruby
conf.enable_cxx_exception
```

#### C++ exception disabling

If your compiler does not support C++, and you want to ensure
you don't use mrbgem written in C++, you can explicitly disable
C++ exception, add following:

```ruby
conf.disable_cxx_exception
```

and you will get an error when you try to use C++ gem.
Note that it must be called before `enable_cxx_exception` or `gem` method.

### Debugging mode

To enable debugging mode add the following:

```ruby
conf.enable_debug
```

When debugging mode is enabled

- Macro `MRB_DEBUG` would be defined.
  - Which means `mrb_assert()` macro is enabled.
- Debug information of irep would be generated by `mrbc`.
  - Because `-g` flag would be added to `mrbc` runner.
    - You can have better backtrace of mruby scripts with this.

### Define log

To list every define the build compiles with, and where each came from:

```console
$ rake defines
Defines of 'host':
  HAVE_SYS_RESOURCE_H  mruby-process cc    mrbgems/mruby-process/mrbgem.rake:37
  MRB_DEBUG            compilers internal  build_config/host-debug.rb:5 (via enable_debug)
  MRB_USE_BIGINT       conf                mrbgems/mruby-bigint/mrbgem.rake:5
```

The middle column is `conf` for `conf.defines`, a compiler name for that
compiler's own list, or a gem name for the gem's own compiler. A define set
twice is marked `[FOO=1 wins]` on the losing row.

To print the same tables at the start of every build:

```ruby
conf.define_log
```

### File prefix map

Every build keeps the paths of this machine out of what it compiles, writing
the tree as `.` and the build directory as `build`. Two build directories at
the same depth compile the same thing, and `ccache` can share the objects.

To choose the two names yourself:

```ruby
conf.enable_file_prefix_map source: "mruby", build: "mruby/build"
```

To map another directory, such as a toolchain or a gem outside the tree:

```ruby
conf.file_prefix_map "/opt/toolchain", "toolchain"
```

To compile with the paths as they are:

```ruby
conf.disable_file_prefix_map
```

Do this for a build to be debugged from outside the tree, or tell the
debugger where the sources are (`set substitute-path build /path/to/build`
in gdb). A compiler without `-ffile-prefix-map` (`cl`, GCC before 8, clang
before 10) is not given it.

### Compilation database

Every target writes a `compile_commands.json` into its build directory. To
skip it:

```ruby
conf.disable_compile_commands
```

The copy at the source root is the `host` target's, or the first target's.
To choose another target:

```ruby
conf.enable_compile_commands default: true
```

### Size program

The `size` program that fills `size.json` is found by the C compiler's
prefix. To name it:

```ruby
conf.size = "arm-none-eabi-size"
```

## Cross-Compilation

mruby can also be cross-compiled from one platform to another. To achieve
cross-compilation, the build configuration needs to contain an instance of
`MRuby::CrossBuild`. This instance defines the compilation tools and flags
for the target platform. An example could look like this:

```ruby
MRuby::CrossBuild.new('32bit') do |conf|
  conf.toolchain :gcc

  conf.cc.flags << "-m32"
  conf.linker.flags << "-m32"
end
```

All configuration options of `MRuby::Build` can also be used in
`MRuby::CrossBuild`. You can find examples under the `build_config`
directory.

### Mrbtest in Cross-Compilation

In cross compilation, you can run `mrbtest` on an emulator if
you have it by changing configuration of test runner.

```ruby
conf.test_runner do |t|
  t.command = ... # set emulator. this value must be non nil or false
  t.flags = ... # set flags of emulator

  def t.run(bin) # override `run` if you need to change the behavior of it
    ... # `bin` is the full path of mrbtest
  end
end
```

## Build process

During the build process the `build` directory will be created in the
root directory. The structure of this directory will look like this:

```
+- build
    |
    +- host
        |
        +- LEGAL        <- License description
        |
        +- bin          <- Binaries (mirb, mrbc and mruby)
        |
        +- lib          <- Libraries (libmruby.a)
        |
        +- mrbc         <- Minimal mrbc place
        |
        +- mrbgems      <- Compilation result from mrbgems
        |
        +- mrblib       <- Compilation result from mrblib
        |
        +- src          <- Compilation result from C sources
        |
        +- compile_commands.json  <- Compilation database
        |
        +- size.json    <- Sizes of the artifacts
```

The compilation workflow will look like this:

- compile minimal `mrbc` from `src` and `mrblib` sources
  - compile `mruby-compiler` gem
  - create `build/host/mrbc/bin/mrbc` via `mruby-bin-mrbc` gem
- compile all files under `src` and store result in `build/host/src`
- create `build/host/mrblib/mrblib.c` by compiling all `*.rb` files under `mrblib` with `build/host/mrbc/bin/mrbc`
- compile `build/host/mrblib/mrblib.c` to `build/host/mrblib/mrblib.o`
- create `build/host/lib/libmruby.a` out of all object files (C and Ruby)
- compile (normal) mrbgems specified in the configuration file
- create `build/host/lib/libmruby.a` from object files from gems and from `src`
- create binary commands according to binary gems (e.g. `mirb` and `mruby`)
- copy binaries under `build/host/bin` to `bin` directory

An object is compiled again when its flags or a file it read change. An
edit to the config file alone rebuilds nothing.

```
 _____    ______    ____    ____    _____    _____    ____
| CC  |->|AR    |->|CC  |->|CC  |->|AR   |->|CC   |->|CC  |
| *.c |  |core.a|  |mrbc|  |*.rb|  |lib.a|  |mruby|  |mirb|
 -----    ------    ----    ----    -----    -----    ----
```

### Cross-Compilation

In case of a cross-compilation to `i386` the `build` directory structure looks
like this:

```
+- build
    |
    +- host
    |   |
    |   +- bin           <- Native Binaries
    |   |
    |   +- lib           <- Native Libraries
    |   |
    |   +- mrbc          <- Minimal mrbc place
    |   |
    |   +- mrbgems
    |   |
    |   +- src
    |
    +- i386
        |
        +- bin            <- Cross-compiled Binaries
        |
        +- include        <- Header Directory
        |
        +- lib            <- Cross-compiled Libraries
        |
        +- mrbgems
        |
        +- mrblib
        |
        +- src
```

An extra directory is created for the target platform. In case you
compile for `i386` a directory called `i386` is created under the
build directory.

The cross-compilation workflow starts in the same way as the normal
compilation by compiling all _native_ libraries and binaries. The target
borrows the native `mrbc` of `host` when the two builds define the same
things for it, and otherwise gets a native `mrbc` of its own under
`build/mrbc/`. Afterwards the cross-compilation process proceeds like this:

- cross-compile all files under `src` and store result in `build/i386/src`
- create `build/i386/mrblib/mrblib.c` by compiling all `*.rb` files under `mrblib` with the native `mrbc` chosen above
- cross-compile `build/i386/mrblib/mrblib.c` to `build/i386/mrblib/mrblib.o`
- create `build/i386/lib/libmruby.a` from object files from gems and from `src`
- create binary commands according to binary gems (e.g. `mirb` and `mruby`)
- copy binaries under `build/host/bin` to `bin` directory

```
 ______________________________________________________________
|              Native Compilation for Host System             |
|      _____      ______      ____      ____      _____       |
|     | CC  | -> |AR    | -> |CC  | -> |CC  | -> |AR   |      |
|     | *.c |    |core.a|    |mrbc|    |*.rb|    |lib.a|      |
|      -----      ------      ----      ----      -----       |
 --------------------------------------------------------------
                                ||
                               \||/
                                \/
 ________________________________________________________________
|             Cross Compilation for Target System                |
|  _____      _____      _____      ____      ______      _____  |
| | CC  | -> |AR   | -> |CC   | -> |CC  | -> |AR    | -> |CC   | |
| | *.c |    |lib.a|    |mruby|    |mirb|    |core.a|    |mrbc | |
|  -----      -----      -----      ----      ------      -----  |
 ----------------------------------------------------------------
```

### compile_commands.json

Every target writes a `compile_commands.json` of its compiles, for editors
and clang tools. To write it without building:

```console
$ rake compile_commands.json
```

Point `clangd --compile-commands-dir` at a build directory to read the tree
as that target. The copy at the source root is the `host` target's;
`MRUBY_CDB_TARGET` names another for one run. Sources no build compiles are
covered by `compile_flags.txt` at the source root.

### size.json

Every target writes a `size.json` of its artifacts: the sizes of `libmruby.a`
and the executables, with their sections and object files.

```console
$ rake size.json    # write the file
$ rake size         # print it as a table, one per target
```

## Build Configuration Examples

### Minimal Library

To build a minimal mruby library you need to use the Cross Compiling
feature due to the reason that there are functions (e.g. stdio) which
can't be disabled for the main build.

```ruby
MRuby::CrossBuild.new('minimal') do |conf|
  conf.toolchain :gcc
  conf.cc.defines << 'MRB_NO_STDIO'
end
```

This configuration defines a cross compile build called 'minimal' which
is using the GCC and compiles for the host machine. It also disables
all usages of stdio and doesn't compile any binaries (e.g. `mrbc`).

### Small Binary

For a target with little flash, the largest part to leave out is the
compiler. Compile the scripts to bytecode with `mrbc` on the build host,
and run them on the target with `mrb` (`mruby-bin-mrb`), which has no
compiler, in place of `mruby`:

```ruby
MRuby::Build.new do |conf|          # the build host: mrbc
  conf.toolchain :gcc
  conf.gem core: 'mruby-bin-mrbc'
end

MRuby::CrossBuild.new('small') do |conf|
  conf.toolchain :gcc
  conf.ports :posix                 # the HAL port mruby-io uses
  conf.gembox 'stdlib'
  conf.gembox 'stdlib-ext'
  conf.gembox 'stdlib-io'
  conf.gembox 'math'
  conf.gem core: 'mruby-bin-mrb'
end
```

```console
$ mrbc -o app.mrb app.rb    # on the build host
$ mrb app.mrb               # on the target
```

The compiler (Prism and the code generator) is about a third of the
`mruby` binary built from the `default` gembox. Without it, `eval`,
`Binding` and `mirb` are not available, and no gem that depends on
`mruby-compiler` can be included.

The compiler flags help as well. The `gcc` and `clang` toolchains compile
with `-g -O3`, which favors speed:

```ruby
conf.cc.flags << '-Os'
conf.cc.flags << %w(-ffunction-sections -fdata-sections)
conf.linker.flags << '-Wl,--gc-sections'      # -Wl,-dead_strip on macOS
conf.cc.flags << '-fno-asynchronous-unwind-tables'
```

- `-Os` optimizes for size; on x86-64 it takes about 30% off the code,
  and the VM runs about 30% slower.
- `-O2` is the middle way: about 14% off the code, and up to about 10%
  slower (optcarrot 9%; `fib` and `bm_shapes` the same).
- `-ffunction-sections -fdata-sections` with `--gc-sections` lets the
  linker drop functions nothing calls. It saves only a few percent for
  `mruby` itself, because every method a gem defines is referenced from a
  method table, but more where an application links `libmruby.a` and uses
  a part of its C API.
- `-fno-asynchronous-unwind-tables` leaves out the `.eh_frame` tables that
  only debuggers, profilers and sanitizers read to walk the stack. On
  x86-64 Linux they are about 190 KB, a tenth of the `mruby` binary. A
  bare-metal toolchain usually does not emit them for C at all. Do not
  use it with `conf.enable_cxx_abi`, which needs them to throw an exception
  through C frames, or on mingw-w64 targets, where `longjmp` uses them.

Compare sizes with `size`, or after `strip`: the `-g` in the default flags
makes the file much larger than what is loaded.

On a host OS, the linker builds a position independent executable (PIE)
by default. mruby keeps its method tables and the bytecode of `mrblib` in
read-only data full of pointers, and in a PIE each of those pointers
needs a relocation entry, which the loader applies at startup. For the
`mruby` binary of the `default` gembox on x86-64 Linux, the entries take
about 120 KB, and applying them leaves about 100 KB of the read-only data
written in each process. Two linker flags avoid this:

```ruby
conf.linker.flags << '-no-pie'                         # no relocations
conf.linker.flags << '-Wl,-z,pack-relative-relocs'     # or: packed ones
```

- `-no-pie` leaves out both the entries and the writes, but the binary is
  always loaded at the same address, without address space layout
  randomization (ASLR).
- `-Wl,-z,pack-relative-relocs` keeps a PIE and ASLR and packs the entries
  into a few KB, but the loader still writes the data. It needs binutils
  2.38 and glibc 2.36 or later.

A target without an OS links at a fixed address anyway and needs neither.

## Test Environment

mruby's build process includes a test environment. In case you start the testing
of mruby, a native binary called `mrbtest` will be generated and executed.
This binary contains all test cases which are defined under `test/t`. In case
of a cross-compilation an additional cross-compiled `mrbtest` binary is
generated. You can copy this binary and run on your target system.

`mrbtest -v` names each test as it runs. A test that has to loop, recurse or
allocate far past what the behaviour it checks needs, to reach a limit such as
a symbol GC sweep or a C stack overflow, is marked with `stress` at the top of
its block and is held back by default; the summary counts them on a `Stress:`
line. Run them with `mrbtest -s`, or with `MRBTEST_STRESS=1` in the
environment, which also reaches `rake test`.

## Embedding `mruby` in Your Application

After the build, you will get `libmruby.a`. You can link it to your application.

For compiler options and library path, you can use `mruby-config` command for
convenience. `mruby-config` command prints the configuration used for `libmruby.a`.

```console
$ mruby-config --help
Usage: mruby-config [switches]
  switches:
  --cc                        print C compiler name
  --cflags                    print flags passed to C compiler
  --cxx                       print C++ compiler name
  --cxxflags                  print flags passed to C++ compiler
  --as                        print assembler name
  --asflags                   print flags passed to assembler
  --objc                      print Objective C compiler name
  --objcflags                 print flags passed to Objective C compiler
  --ld                        print linker name
  --ldflags                   print flags passed to linker
  --ldflags-before-libs       print flags passed to linker before linked libraries
  --libs                      print linked libraries
  --libmruby-path             print libmruby path
  --help                      print this help
```

For example, when you have a C source file (`c.c`) and try to
compile and link it with `libmruby.a`, you can run the following command,

```
`mruby-config --cc --cflags` c.c `mruby-config --ldflags --libs`
```

When you use `make`, add following lines in `Makefile`

```
MRB_CONFIG = <path-to-mruby-config>
CFLAGS = `$(MRB_CONFIG) --cflags`
LDFLAGS = `$(MRB_CONFIG) --ldflags`
LIBS = `$(MRB_CONFIG) --libs`
```

## Install

To install the files in the `bin`, `include` and `lib` directories generated by the "host" build target into a system directory, do the following:

```console
$ rake install
```

If there are multiple build targets in the build configuration file, to install the products of all build targets, do the following:

```console
$ rake install:full
```

To install only one of several build targets, e.g., the "its-mine" build target, do the following:

```console
$ rake install:full:its-mine
```

To install only the executable files, do the following:

```console
$ rake install_bin              # only "host" build target
$ rake install:bin              # all build targets
$ rake install:bin:its-mine     # only "its-mine" build target
```

### Installation Directory

The installation directory is `/usr/local` for the "host" build target and `/usr/local/mruby/<build-name>` for the others.
To change them, you can set the environment variable `PREFIX` or use `MRuby::Build#install_prefix = dir` in your build configuration file.

The `PREFIX` environment variable affects all build targets and changes the `/usr/local` part.

The `MRuby::Build#install_prefix` can be set for each individual build target.
In this case, the environment variable `PREFIX` is ignored.

Also, if the environment variable `DESTDIR` is set, it will prepend to the path obtained by `install_prefix` to determine the final write directory.
This is intended for temporary file expansion by the user's package work.

---

To summarize:

- The default value of the environment variable `PREFIX` is `/usr/local`.
- For the "host" build target, the default value of `MRuby::Build#install_prefix` is `<PREFIX>`.
- For a build target other than "host", the default value of `MRuby::Build#install_prefix` is `<PREFIX>/mruby/<build-name>`.
- If the environment variable `DESTDIR` is set, the actual write directory is `<DESTDIR>/<MRuby::Build#install_prefix>`.

### Excluded files

In some cases there are files that you do not want to install.
In such cases, add a file path filter to the array object `MRuby::Build#install_excludes` to exclude them.

The following is an object that can be defined as a file path filter.
The `path` variable that appears is a relative path based on `MRuby::Build#build_dir`.

- string objects: files matched by `string.match?(path)` are excluded.
- regexp object: files matched by `regexp.match?(path)` are excluded.
- proc object: files which return true with `proc.call(path)` are excluded.

```ruby
# exclude bin/mrbc
conf.install_excludes << exefile("bin/mrbc")

# exclude all files under lib/ directory
conf.install_excludes << %r(^lib/)

# exclude bin/mrbtest, but in this case it is recommended to use string instead of proc
conf.install_excludes << proc { |path|
  path == exefile("bin/mrbtest")
}
```

## Tips

- If you see compilation troubles, try `rake clean` first.
