require "mruby/source"

module MRuby
  class Amalgam
    # Top-level headers to include (internal dependencies are inlined recursively)
    # mruby.h is the main header - it includes value.h, gc.h, version.h with proper macro order
    # Note: internal.h is NOT included here - it goes in mruby.c
    HEADER_ORDER = %w[
      mruby.h
      mruby/array.h
      mruby/string.h
      mruby/hash.h
      mruby/class.h
      mruby/proc.h
      mruby/range.h
      mruby/variable.h
      mruby/numeric.h
      mruby/error.h
      mruby/data.h
      mruby/istruct.h
      mruby/mempool.h
      mruby/debug.h
      mruby/dump.h
      mruby/irep.h
      mruby/re.h
      mruby/throw.h
      mruby/khash.h
      mruby/endian.h
      mruby/presym.h
      mruby/compile.h
    ].freeze

    # Boxing headers are conditionally included
    BOXING_HEADERS = %w[
      mruby/boxing_no.h
      mruby/boxing_word.h
      mruby/boxing_nan.h
    ].freeze

    # Core sources in recommended order
    CORE_SOURCE_ORDER = %w[
      allocf.c
      readnum.c
      readint.c
      fp_uscale.c
      state.c
      symbol.c
      class.c
      object.c
      gc.c
      mempool.c
      variable.c
      array.c
      hash.c
      string.c
      unicase.c
      range.c
      numeric.c
      numops.c
      proc.c
      refinement.c
      kernel.c
      enum.c
      error.c
      backtrace.c
      vm.c
      load.c
      dump.c
      cdump.c
      codedump.c
      print.c
      debug.c
      etc.c
      version.c
      init.c
    ].freeze

    def initialize(build)
      @build = build
      @processed_guards = {}
      @processed_headers = []  # Track header paths for include transformation
      @xmacro_cache = {}
      @private_header_statics = {}  # static names in the current gem's private headers
      # Pre-collect gem header names for include transformation
      build_gem_header_map(library_gems)
    end

    # Resolve an include to the gem header file providing it. Basename
    # resolution ("io_hal.h", "../include/mrc_ccontext.h") only applies to
    # quoted includes: an angle include of a basename (#include <time.h>)
    # names a system header even when some gem ships a header with the same
    # basename (mruby/time.h).
    def gem_header_path(header, quote_type)
      @gem_header_map[header] ||
        (quote_type == '"' ? @gem_header_basenames[File.basename(header)] : nil)
    end

    # Include dirs holding a gem's own headers: its include/ dir, the
    # gem-local ones its mrbgem.rake adds (mruby-compiler's vendored
    # vendor/prism/include) and the ones it writes under the build tree for the
    # headers it generates (mruby-compiler's prism/ast.h and
    # prism/internal/diagnostic.h, built from the templates). Only the paths the gem
    # itself adds count: the build's own include dirs carry the core headers,
    # which belong to the amalgamated mruby.h, not to a gem. Another gem's
    # include dir, added here as a dependency, is left to that gem's own
    # entry.
    def gem_include_dirs(gem)
      gem_root = File.expand_path(gem.dir)
      build_root = File.expand_path(@build.build_root)
      own_paths = gem.cc.include_paths - @build.cc.include_paths
      dirs = ["#{gem.dir}/include"] + own_paths
      dirs.map { |d| File.expand_path(d) }
        .select { |d| d.start_with?("#{gem_root}/") || d.start_with?("#{build_root}/") }
        .select { |d| File.directory?(d) }
        .uniq
    end

    # Map every header name a gem source may #include to the file providing
    # it: @gem_header_map keys paths relative to each include dir
    # ("prism/ast.h"), @gem_header_basenames keys bare basenames ("io_hal.h")
    # for quoted includes. *.inc files are included for X-macro tables like
    # mruby-compiler's mrc_presym.inc.
    def build_gem_header_map(gems)
      @gem_header_map = {}
      @gem_header_basenames = {}
      gems.each do |gem|
        gem_include_dirs(gem).each do |inc|
          Dir.glob("#{inc}/**/*.{h,inc}").each do |path|
            rel_path = path.sub("#{inc}/", "")
            @gem_header_map[rel_path] ||= path
            @gem_header_basenames[File.basename(rel_path)] ||= path
          end
        end
      end
    end

    # Headers without an include guard are X-macro tables (mrc_ops.h,
    # mrc_presym.inc): their expansion depends on macros defined at each
    # include site, so they must be inlined every time, never deduplicated.
    def gem_xmacro_path(header, quote_type)
      path = gem_header_path(header, quote_type)
      return nil unless path
      unless @xmacro_cache.key?(path)
        @xmacro_cache[path] =
          extract_include_guard(File.read(path, mode: "rb")).nil?
      end
      @xmacro_cache[path] ? path : nil
    end

    def generate_header(output_path)
      FileUtils.mkdir_p(File.dirname(output_path))
      _pp "GEN", output_path.relative_path

      File.open(output_path, "w:binary") do |f|
        write_header_preamble(f)
        write_ordered_headers(f)
        # Boxing headers are inlined at their include point in value.h
        # Presym headers are inlined via presym.h -> enable.h -> id.h
        write_gem_headers(f)
        write_header_postamble(f)
      end
    end

    def generate_source(output_path)
      FileUtils.mkdir_p(File.dirname(output_path))
      _pp "GEN", output_path.relative_path

      File.open(output_path, "w:binary") do |f|
        write_source_preamble(f)
        write_internal_headers(f)
        write_core_sources(f)
        write_generated_sources(f)
        write_gem_sources(f)
      end
    end

    private

    def include_dir
      "#{MRUBY_ROOT}/include"
    end

    def build_include_dir
      "#{@build.build_dir}/include"
    end

    def src_dir
      "#{MRUBY_ROOT}/src"
    end

    # Filter out binary gems (they have main() functions)
    def library_gems
      @build.gems.reject { |gem| gem.name.start_with?("mruby-bin-") }
    end

    # ========== Header Generation ==========

    def write_header_preamble(f)
      f.puts <<~PREAMBLE
        /*
        ** mruby amalgamated header
        ** Generated from mruby source files
        **
        ** This file is auto-generated. Do not edit directly.
        */

        #ifndef MRUBY_AMALGAM_H
        #define MRUBY_AMALGAM_H
      PREAMBLE

      write_baked_defines(f)

      f.puts <<~PREAMBLE

        #ifdef __cplusplus
        #define __STDC_LIMIT_MACROS
        #define __STDC_CONSTANT_MACROS
        #define __STDC_FORMAT_MACROS
        #endif

        #include <stdarg.h>
        #include <stdint.h>
        #include <stddef.h>
        #include <limits.h>
        #include <string.h>

      PREAMBLE

      write_revision_define(f)
    end

    # Ahead of every #include, the way each -D of the real build's command
    # line precedes every header: a feature test macro such as _GNU_SOURCE
    # is dead once the first libc header has been read.
    def write_baked_defines(f)
      build_defines = collect_build_defines
      unless build_defines.empty?
        f.puts "\n/* Build configuration defines */"
        build_defines.each do |name, value|
          f.puts "#ifndef #{name}"
          f.puts(value ? "#define #{name} #{value}" : "#define #{name}")
          f.puts "#endif"
        end
      end
      write_gem_cc_defines(f, library_gems)
    end

    # The revision the amalgam was generated from, ahead of the version.h that
    # reads it: the real build hands it to `src/version.c` through a generated
    # `mruby/revision.h` that the consumer of the amalgam has no copy of, so
    # without this the amalgam would report `"HEAD"` for a revision it knows.
    def write_revision_define(f)
      return if MRuby::Source::MRUBY_FULL_REVISION.empty?

      f.puts "/* The source revision this amalgam was generated from */"
      {"MRUBY_REVISION" => MRuby::Source::MRUBY_REVISION,
       "MRUBY_FULL_REVISION" => MRuby::Source::MRUBY_FULL_REVISION}.each do |name, revision|
        f.puts "#ifndef #{name}"
        f.puts "#define #{name} #{revision.inspect}"
        f.puts "#endif"
      end
      f.puts
    end

    # The defines this build compiles with, which the consumer must compile with
    # too: they decide the layout of `mrb_value` and `mrb_state` and which
    # functions exist, so a header read without them describes a different
    # mruby than the one in mruby.c. The build config writes most of them
    # (`MRB_NO_STDIO`, `MRB_INT64`, the boxing choice), a gem writes the rest
    # through `spec.build.defines` (`MRB_USE_BIGINT`, `HAVE_MRUBY_IO_GEM`);
    # neither is distinguishable from the header's side, so both are emitted.
    #
    # `internal_defines` is left out on purpose: it holds what the build adds
    # from its own switches, and `MRB_USE_CXX_ABI` there would make the header
    # unusable from C. `cxx.defines` is left out for the same reason, the
    # amalgam being C. The consumer that wants a C++ build passes those itself.
    def collect_build_defines
      defines = {}
      [@build.defines, @build.cc.defines].flatten.each do |d|
        name, value = d.to_s.split("=", 2)
        next unless name =~ /\A[A-Za-z_][A-Za-z0-9_]*\z/
        next if name.start_with?("__STDC_")
        # First writer wins, `@build.defines` over `@build.cc.defines`, which is
        # the way the two land on the command line: `all_flags` puts
        # `build.defines` last and the last `-D` of a name is the one in effect.
        # `||=` would be wrong here, a valueless define holding nil.
        defines[name] = value unless defines.key?(name)
      end
      defines.sort
    end

    def write_header_postamble(f)
      f.puts <<~POSTAMBLE

        #endif /* MRUBY_AMALGAM_H */
      POSTAMBLE
    end

    def write_ordered_headers(f)
      # Process top-level headers; internal includes are recursively inlined
      HEADER_ORDER.each do |header|
        path = "#{include_dir}/#{header}"
        next unless File.exist?(path)
        write_header_content(f, header, path)
      end
    end

    def write_boxing_headers(f)
      f.puts "\n/* Boxing type selection */"
      f.puts "#if defined(MRB_NAN_BOXING)"
      write_header_content(f, "mruby/boxing_nan.h", "#{include_dir}/mruby/boxing_nan.h")
      f.puts "#elif defined(MRB_WORD_BOXING)"
      write_header_content(f, "mruby/boxing_word.h", "#{include_dir}/mruby/boxing_word.h")
      f.puts "#else"
      write_header_content(f, "mruby/boxing_no.h", "#{include_dir}/mruby/boxing_no.h")
      f.puts "#endif"
    end

    def write_presym_headers(f)
      presym_dir = "#{@build.build_dir}/include/mruby/presym"
      return unless File.directory?(presym_dir)

      %w[id.h table.h].each do |header|
        path = "#{presym_dir}/#{header}"
        next unless File.exist?(path)
        write_header_content(f, "mruby/presym/#{header}", path)
      end
    end

    # The directories a gem's exported headers are found under, in the
    # order they are written: the selected port's include/ first, since the
    # gem's HAL header includes the port's feature header and has to come
    # after it.  A header elsewhere under ports/<name>/ is the port's own
    # and is not written here.
    def gem_header_roots(gem)
      [gem.port_include_dir, "#{gem.dir}/include"].compact
        .select { |d| File.directory?(d) }
    end

    def write_gem_headers(f)
      library_gems.each do |gem|
        roots = gem_header_roots(gem)
        next if roots.empty?

        paths = roots.flat_map { |root| Dir.glob("#{root}/**/*.h") }
        order_gem_headers(paths, roots).each do |path|
          rel_path = header_rel_path(path, roots)
          # X-macro tables are inlined at each include site instead
          next if gem_xmacro_path(rel_path, '"')
          write_header_content(f, "#{gem.name}: #{rel_path}", path)
          # Also track the relative path for source include transformation
          # (handles includes like #include "io_hal.h")
          @processed_headers << rel_path unless @processed_headers.include?(rel_path)
        end
      end
    end

    # Defines a gem's mrbgem.rake adds to its own cc (e.g. mruby-compiler's
    # MRC_TARGET_MRUBY and PRISM_XALLOCATOR). In a normal build these are
    # command-line flags for that gem's objects only; the amalgam consumer
    # compiles with a plain cc invocation, so embed them before the headers
    # that need them. #ifndef lets the consumer override valued ones.
    def write_gem_cc_defines(f, gems)
      defines = {}
      build_defines = @build.cc.defines.flatten.map { |d| d.to_s }
      gems.each do |gem|
        (gem.cc.defines.flatten.map { |d| d.to_s } - build_defines).each do |d|
          name, value = d.split("=", 2)
          next unless name =~ /\A[A-Za-z_][A-Za-z0-9_]*\z/
          next if name.start_with?("__STDC_")
          # MRB_* configuration belongs to the whole build (it changes how
          # mruby.h itself is interpreted, e.g. value boxing); embedding it
          # in one translation unit would split the ABI. MRBGEM_* version
          # strings are not valid C constants.
          next if name.start_with?("MRB_", "MRBGEM_")
          defines[name] ||= value
        end
      end
      return if defines.empty?

      f.puts "\n/* Gem compiler defines */"
      defines.sort.each do |name, value|
        f.puts "#ifndef #{name}"
        f.puts(value ? "#define #{name} #{value}" : "#define #{name}")
        f.puts "#endif"
      end
    end

    # Order a gem's headers so each header is emitted after the intra-gem
    # headers it includes. Alphabetical order is wrong: mruby-compiler's
    # mrc_ccontext.h sorts before its dependency mrc_common.h, which left the
    # base types defined too late in the amalgam (see issue #6929). Mutual
    # includes (e.g. mrc_ccontext.h <-> mrc_pool.h) form cycles that the real
    # build resolves with include guards; a DFS post-order breaks them stably
    # by skipping headers already on the current path.
    # The name a header is included by: its path under whichever of
    # `roots` holds it.
    def header_rel_path(path, roots)
      root = roots.find { |r| path.start_with?("#{r}/") }
      root ? path.sub("#{root}/", "") : path
    end

    # `paths` in an order every header follows the ones it includes, when
    # those are among `paths` themselves.  A header is named by its path
    # under whichever of `roots` it sits in, so the port's feature header
    # and the HAL header that includes it order the same way two headers
    # under include/ do.
    def order_gem_headers(paths, roots)
      roots = Array(roots)
      by_name = {}
      paths.each { |p| by_name[header_rel_path(p, roots)] = p }

      deps = {}
      by_name.each do |rel, path|
        included = File.read(path, mode: "rb").scan(/^\s*#\s*include\s+"([^"]+)"/).flatten
        deps[rel] = included.select { |h| by_name.key?(h) }.uniq
      end

      ordered = []
      state = {}   # rel => :active (on path) | :done
      visit = lambda do |rel|
        return if state[rel]
        state[rel] = :active
        deps[rel].sort.each { |d| visit.call(d) unless state[d] == :active }
        state[rel] = :done
        ordered << by_name[rel]
      end
      by_name.keys.sort.each { |rel| visit.call(rel) }
      ordered
    end

    def write_header_content(f, name, path)
      return unless File.exist?(path)

      content = File.read(path, mode: "rb")
      guard = extract_include_guard(content)

      # Skip if already processed
      if guard && @processed_guards[guard]
        f.puts "/* #{name} - already included */"
        return
      end
      @processed_guards[guard] = true if guard
      @processed_headers << name  # Track header path for include transformation

      f.puts "\n/* ======== #{name} ======== */"
      content = strip_include_guard(content, guard) if guard
      content = transform_includes(content, inline: true)
      f.puts content
    end

    # ========== Source Generation ==========

    def write_source_preamble(f)
      f.puts <<~PREAMBLE
        /*
        ** mruby amalgamated source
        ** Generated from mruby source files
        **
        ** This file is auto-generated. Do not edit directly.
        */

        /* Marks a translation unit that holds the whole runtime rather than
        ** one source file. Sources that ask the compiler for whole-callgraph
        ** work (src/vm.c and __attribute__((flatten))) read this to keep the
        ** request scoped the way a per-file build scopes it. */
        #ifndef MRB_AMALGAMATION
        #define MRB_AMALGAMATION 1
        #endif

        /* The presym numbers as an enum, which is what src/symbol.c asks
        ** for so that their names reach the debug information; here the
        ** whole runtime is one translation unit, so the enum serves it all. */
        #ifndef MRB_PRESYM_ENUM
        #define MRB_PRESYM_ENUM 1
        #endif

        #include "mruby.h"

      PREAMBLE
    end

    # Whether mruby/internal.h reaches mruby.h. A gem header that includes it
    # is inlined into mruby.h along with everything it includes, so the
    # declarations land there rather than only here. Read from the gem headers
    # rather than from mruby.h, because the two files are generated by separate
    # instances and in either order.
    def internal_header_in_public?
      return @internal_in_public unless @internal_in_public.nil?

      @internal_in_public = library_gems.any? do |gem|
        gem_include = "#{gem.dir}/include"
        next false unless File.directory?(gem_include)
        Dir.glob("#{gem_include}/**/*.h").any? do |path|
          File.read(path, mode: "rb") =~ /^\s*#\s*include\s*[<"]mruby\/internal\.h[>"]/
        end
      end
    end

    # The include guard mruby/opcode.h and mruby-compiler's mrc_opcode.h
    # share, a TU normally seeing only one of the two.
    OPCODE_GUARD = "MRUBY_OPCODE_H"

    # Whether a gem header claiming that guard reaches mruby.h, as
    # mruby-compiler's mrc_opcode.h does. It declares the same enum and the
    # same operand-read macros as mruby/opcode.h; what differs is the six
    # operand-fetch macros, and an include of either header re-points those.
    # Read from the gem headers for the same reason as above.
    def opcode_header_in_public?
      return @opcode_in_public unless @opcode_in_public.nil?

      @opcode_in_public = library_gems.any? do |gem|
        gem_header_roots(gem).any? do |root|
          Dir.glob("#{root}/**/*.h").any? do |path|
            extract_include_guard(File.read(path, mode: "rb")) == OPCODE_GUARD
          end
        end
      end
    end

    def write_internal_headers(f)
      f.puts "/* ======== Internal headers ======== */"

      # mruby.c includes mruby.h, so where a gem header has already put
      # mruby/internal.h there, emitting it again redefines everything in it,
      # and the forward declarations below name the same functions `static`,
      # contradicting the non-static declarations mruby.h now carries. What
      # they are for, a declaration ahead of the definition, is what those
      # declarations already give.
      if internal_header_in_public?
        f.puts "/* mruby/internal.h - already in mruby.h */"
      else
        # Forward declarations needed for amalgamation
        # (functions called before defined due to source file ordering)
        # Note: mrb_irep_catch_handler_table is static inline in internal.h, no forward decl needed
        f.puts <<~FORWARD
          /* Forward declarations for amalgamation */
          static void mrb_irep_free(mrb_state *mrb, mrb_irep *irep);
          static mrb_value mrb_class_find_path(mrb_state *mrb, struct RClass *c);
          static void mrb_method_added(mrb_state *mrb, struct RClass *c, mrb_sym mid);
          static void mrb_proc_copy(mrb_state *mrb, struct RProc *a, const struct RProc *b);
          static size_t mrb_gc_mark_range(mrb_state *mrb, struct RRange *r);
          static void mrb_ary_decref(mrb_state *mrb, mrb_shared_array *shared);
          static mrb_int mrb_proc_arity(const struct RProc *p);
        FORWARD

        # internal.h
        internal_path = "#{include_dir}/mruby/internal.h"
        if File.exist?(internal_path)
          content = File.read(internal_path, mode: "rb")
          content = strip_include_guard(content, extract_include_guard(content))
          content = transform_source_includes(content)
          f.puts "\n/* mruby/internal.h */"
          f.puts content
        end
      end

      # presym/table.h (generated, needed by symbol.c)
      table_path = "#{build_include_dir}/mruby/presym/table.h"
      if File.exist?(table_path)
        content = File.read(table_path, mode: "rb")
        content = transform_source_includes(content)
        f.puts "\n/* mruby/presym/table.h */"
        f.puts content
      end

      # value_array.h (internal src header)
      value_array_path = "#{src_dir}/value_array.h"
      if File.exist?(value_array_path)
        content = File.read(value_array_path, mode: "rb")
        content = strip_include_guard(content, extract_include_guard(content))
        content = transform_source_includes(content)
        f.puts "\n/* src/value_array.h */"
        f.puts content
      end

      # mruby/opcode.h is not among the headers mruby.h is built from: its
      # operand-fetch macros (FETCH_*) are one of two variants, so an
      # include site re-points them rather than the file carrying either.
      # Where a gem header has already put the same include guard in
      # mruby.h, emitting this one too would redeclare the opcode enum.
      opcode_path = "#{include_dir}/mruby/opcode.h"
      if opcode_header_in_public?
        f.puts "\n/* mruby/opcode.h - already in mruby.h */"
      elsif File.exist?(opcode_path)
        content = File.read(opcode_path, mode: "rb")
        content = strip_include_guard(content, extract_include_guard(content))
        content = transform_source_includes(content)
        f.puts "\n/* mruby/opcode.h */"
        f.puts content
      end
    end

    def write_core_sources(f)
      f.puts "\n/* ======== Core sources ======== */"

      CORE_SOURCE_ORDER.each do |source|
        path = "#{src_dir}/#{source}"
        next unless File.exist?(path)
        write_source_content(f, "src/#{source}", path)
      end

      # Clear potentially conflicting macros from core sources
      write_macro_cleanup(f, "core")
    end

    def write_generated_sources(f)
      # mrblib.c - compiled Ruby stdlib
      mrblib_path = "#{@build.build_dir}/mrblib/mrblib.c"
      if File.exist?(mrblib_path)
        write_source_content(f, "mrblib.c", mrblib_path)
      end
    end

    # Macros that may conflict between source files in amalgamation
    # These are #undef-ed after each source file within a gem
    CONFLICTING_MACROS = %w[
      mrb_stat
      mrb_lstat
      mrb_fstat
      lesser
      greater
      CASE
      NEXT
      JUMP
      CALL
      node_type
      push
      pop
      peek
      NUMERIC_SHIFT_WIDTH_MAX
      numerator
      denominator
    ].freeze

    # File-local names defined in a C source: static functions and tables,
    # plus struct/union/enum tags defined at file scope. mruby style puts
    # the name at the start of the line after the type:
    #   static mrb_value
    #   ary_pop(mrb_state *mrb, ...)
    # so scan both same-line and next-line forms.
    def collect_static_syms(paths)
      syms = {}
      paths.each do |path|
        content = File.read(path, mode: "rb")
        content.scan(/^static\s+(?:const\s+)?[\w\s\*]*?\b([a-z_][a-z0-9_]*)\s*[(\[=]/) do |(name)|
          syms[name] = true
        end
        content.scan(/^static\s+(?:const\s+)?[\w\s\*]*?\n([a-z_][a-z0-9_]*)\s*\(/) do |(name)|
          syms[name] = true
        end
        content.scan(/^(?:typedef\s+)?(?:struct|union|enum)\s+([a-z_][a-z0-9_]*)\s*\{/) do |(name)|
          syms[name] = true
        end
      end
      syms
    end

    def seen_static_syms
      @seen_static_syms ||= collect_static_syms(
        CORE_SOURCE_ORDER.map { |s| "#{src_dir}/#{s}" }.select { |p| File.exist?(p) })
    end

    # Within the amalgamated mruby.c, a gem's static helpers can collide
    # with same-named static symbols in core sources or earlier gems
    # (mruby-bigint and mruby-regexp both define a `pool_alloc`). Rename
    # the colliding ones for the span of the gem's sources with #define,
    # which rewrites definitions and uses consistently.
    def write_static_renames(f, gem, sources)
      gem_syms = collect_static_syms(sources)
      collisions = gem_syms.keys.select { |s| seen_static_syms[s] }
      seen_static_syms.merge!(gem_syms)
      return [] if collisions.empty?

      f.puts "\n/* Rename #{gem.name} static symbols colliding with earlier ones */"
      write_rename_defines(f, gem, collisions)
      collisions
    end

    def write_rename_defines(f, gem, syms)
      syms.sort.each do |sym|
        f.puts "#define #{sym} #{gem.name.tr('-', '_')}_amalg_#{sym}"
      end
    end

    def write_static_rename_cleanup(f, collisions)
      return if collisions.empty?
      f.puts
      collisions.sort.each { |sym| f.puts "#undef #{sym}" }
    end

    # gem_init.c and gem_mrblib.c are written after every other source of the
    # gem, so the obj walk below leaves them to that step rather than pulling
    # them in with the rest of the generated sources.
    GEM_INIT_SOURCES = %w[gem_init.c gem_mrblib.c].freeze

    # C sources of a gem: the conventional src/ and core/ trees, the first
    # matching ports/<name>/ dir (same fallback chain as the normal build,
    # see Gem::Specification#setup), plus any sources registered only
    # through custom obj file tasks (mruby-compiler's vendored vendor/prism and
    # the prism sources it generates under the build tree), recovered from
    # each obj's file-task prerequisite.
    def gem_source_files(gem)
      source_dirs = ["#{gem.dir}/src", "#{gem.dir}/core"].select { |d| File.directory?(d) }
      @build.effective_ports.each do |port|
        port_dir = "#{gem.dir}/ports/#{port}"
        next unless File.directory?(port_dir)
        # An external HAL provider supplies these entry points instead, and
        # List#resolve_external_hal! has already dropped the port's objs from
        # the build.  The sources have to go with them, or the amalgam ends up
        # with both definitions.
        source_dirs << port_dir unless (gem.port_objs & gem.objs).empty?
        break
      end
      sources = source_dirs.flat_map { |d| Dir.glob("#{d}/**/*.c") }.sort
        .map { |s| File.expand_path(s) }
      gem_prefix = "#{File.expand_path(gem.dir)}/"
      build_prefix = "#{File.expand_path(@build.build_root)}/"
      gem.objs.flatten.each do |obj|
        next unless Rake::Task.task_defined?(obj)
        src = Rake::Task[obj].prerequisites.first
        next unless src && src.end_with?(".c") && File.exist?(src)
        src = File.expand_path(src)
        # The gem's own sources, wherever they sit: in its tree, or under the
        # build tree where it writes the ones it generates (mruby-compiler's
        # prism/src/node.c and friends, built from the templates).
        next unless src.start_with?(gem_prefix) || src.start_with?(build_prefix)
        next if GEM_INIT_SOURCES.include?(File.basename(src))
        sources << src unless sources.include?(src)
      end
      sources
    end

    # The name a source is written under in the amalgam: relative to the gem
    # for its own tree, to the build root for what it generates. An absolute
    # path would name the machine that generated the file.
    def source_label(gem, path)
      [File.expand_path(gem.dir), File.expand_path(@build.build_root)].each do |root|
        return path.sub("#{root}/", "") if path.start_with?("#{root}/")
      end
      File.basename(path)
    end

    def write_gem_sources(f)
      f.puts "\n/* ======== Gem sources ======== */"

      library_gems.each do |gem|
        sources = gem_source_files(gem)

        # Include C sources if the gem has any
        unless sources.empty?
          write_gem_private_headers(f, gem)
          renamed = write_static_renames(f, gem, sources)
          sources.each_with_index do |path, idx|
            local = write_private_header_renames(f, gem, path, renamed)
            write_source_content(f, "#{gem.name}: #{source_label(gem, path)}", path)
            write_static_rename_cleanup(f, local)
            # Clear macros between source files to avoid conflicts
            # (e.g., mrb_stat macro in file.c vs function in file_test.c)
            next if idx == sources.size - 1
            write_macro_cleanup(f, "#{gem.name}/#{File.basename(path)}")
            # the cleanup also drops a rename whose name is in the list
            # (prism's static peek), which the gem's later sources still need
            write_rename_defines(f, gem, renamed & CONFLICTING_MACROS)
          end
          write_static_rename_cleanup(f, renamed)
        end

        # Gem's compiled mrblib (Ruby-only gems like mruby-enum-ext have this)
        gem_mrblib = "#{gem.build_dir}/gem_mrblib.c"
        if File.exist?(gem_mrblib)
          write_source_content(f, "#{gem.name}: gem_mrblib.c", gem_mrblib)
        end

        # Gem's init functions (GENERATED_TMP_mrb_*_gem_init/final)
        # Required for both C and Ruby-only gems
        gem_init = "#{gem.build_dir}/gem_init.c"
        if File.exist?(gem_init)
          write_source_content(f, "#{gem.name}: gem_init.c", gem_init)
        end

        # Clear potentially conflicting macros after each gem
        write_macro_cleanup(f, gem.name)
      end

      # gem_init.c - gem registration
      gem_init_path = "#{@build.build_dir}/mrbgems/gem_init.c"
      if File.exist?(gem_init_path)
        write_source_content(f, "gem_init.c", gem_init_path)
      end
    end

    # The headers of a gem's own include dirs beyond its include/ (the
    # vendored vendor/prism/include and the prism headers generated under the
    # build tree), for its sources, whose includes of them are commented
    # out. mruby.h carries only what include/ reaches, and loses even some
    # of that: prism/internal/*.h is reached by nothing there, and
    # prism/source.h is first inlined under #ifndef
    # PRISM_EXCLUDE_SERIALIZATION, which mruby-compiler defines. Each is
    # written at top level, guard and all, after the ones it includes, so
    # one mruby.h already carries comes out empty.
    def write_gem_private_headers(f, gem)
      @private_header_statics = {}
      roots = gem_header_roots(gem).map { |d| File.expand_path(d) }
      dirs = gem_include_dirs(gem) - roots
      return if dirs.empty?

      paths = dirs.flat_map { |d| Dir.glob("#{d}/**/*.h") }
      written = order_gem_headers(paths, dirs).reject do |path|
        gem_xmacro_path(header_rel_path(path, dirs), '"')
      end
      written.each do |path|
        write_source_content(f, "#{gem.name}: #{header_rel_path(path, dirs)}", path)
      end
      @private_header_statics = collect_static_syms(written)
    end

    # A static of one source that a header written ahead of it by
    # write_gem_private_headers also defines (prism's src/source.c and
    # prism/internal/stringy.h each have an empty_source): the source does
    # not include that header, or its own build would fail, so its own is
    # renamed for the span of that source.
    def write_private_header_renames(f, gem, path, renamed)
      syms = collect_static_syms([path]).keys.select { |s| @private_header_statics[s] } - renamed
      return [] if syms.empty?

      tag = "#{gem.name}_#{File.basename(path, ".*")}".tr("-.", "__")
      f.puts "\n/* Rename #{File.basename(path)} static symbols a header of its gem also defines */"
      syms.sort.each { |sym| f.puts "#define #{sym} #{tag}_amalg_#{sym}" }
      syms
    end

    def write_source_content(f, name, path)
      return unless File.exist?(path)

      content = File.read(path, mode: "rb")
      # For source files, comment out all mruby includes (they're in the header)
      # and inline local includes (like .cstub files)
      source_dir = File.dirname(path)
      content = transform_source_includes(content, source_dir)
      # Drop #line markers (prism's generated sources carry them): they would
      # make compiler diagnostics point into .erb templates instead of the
      # amalgamated file.
      content = content.gsub(/^\s*#\s*line\b.*\n/, "")

      f.puts "\n/* ======== #{name} ======== */"
      f.puts content
    end

    def write_macro_cleanup(f, gem_name)
      f.puts "\n/* Cleanup macros from #{gem_name} to avoid conflicts */"
      CONFLICTING_MACROS.each do |macro|
        f.puts "#ifdef #{macro}"
        f.puts "#undef #{macro}"
        f.puts "#endif"
      end
    end

    # X-macro pattern headers that must be inlined every time they're included
    # (not commented out) because they expand differently based on macro definitions
    XMACRO_HEADERS = %w[
      mruby/ops.h
    ].freeze

    # mruby/opcode.h and mruby-compiler's mrc_opcode.h share an include
    # guard (a TU normally sees only one of them) but their operand-fetch
    # macros differ: mrc code reserves `c` for the mrc_ccontext parameter
    # and fetches the third operand into `cc`. In an amalgamated TU both
    # kinds of consumer appear (the VM reads its operands one way, the
    # compiler's code generator the other), so an include of either header
    # re-points the differing macros to that header's variant.
    OPCODE_FETCH_MACROS = {
      "mruby/opcode.h" => <<~MACROS,
        #define FETCH_BBB() do {a=READ_B(); b=READ_B(); c=READ_B();} while (0)
        #define FETCH_BSS() do {a=READ_B(); b=READ_S(); c=READ_S();} while (0)
        #define FETCH_BBB_1() do {a=READ_S(); b=READ_B(); c=READ_B();} while (0)
        #define FETCH_BSS_1() do {a=READ_S(); b=READ_S(); c=READ_S();} while (0)
        #define FETCH_BBB_2() do {a=READ_B(); b=READ_S(); c=READ_B();} while (0)
        #define FETCH_BBB_3() do {a=READ_S(); b=READ_S(); c=READ_B();} while (0)
      MACROS
      "mrc_opcode.h" => <<~MACROS,
        #define FETCH_BBB() do {a=READ_B(); b=READ_B(); cc=READ_B();} while (0)
        #define FETCH_BSS() do {a=READ_B(); b=READ_S(); cc=READ_S();} while (0)
        #define FETCH_BBB_1() do {a=READ_S(); b=READ_B(); cc=READ_B();} while (0)
        #define FETCH_BSS_1() do {a=READ_S(); b=READ_S(); cc=READ_S();} while (0)
        #define FETCH_BBB_2() do {a=READ_B(); b=READ_S(); cc=READ_B();} while (0)
        #define FETCH_BBB_3() do {a=READ_S(); b=READ_S(); cc=READ_B();} while (0)
      MACROS
    }.freeze

    def opcode_macro_reconciliation(header)
      undefs = %w[FETCH_BBB FETCH_BSS FETCH_BBB_1 FETCH_BSS_1 FETCH_BBB_2 FETCH_BBB_3]
        .map { |m| "#undef #{m}\n" }.join
      "/* #{header}: operand-fetch macro variant */\n" + undefs + OPCODE_FETCH_MACROS[header]
    end

    # The opcode-header name an include refers to, if any; quoted includes
    # also match by basename ("../include/mrc_opcode.h")
    def opcode_header_name(header, quote_type)
      return header if OPCODE_FETCH_MACROS.key?(header)
      base = File.basename(header)
      quote_type == '"' && OPCODE_FETCH_MACROS.key?(base) ? base : nil
    end

    def transform_source_includes(content, source_dir = nil)
      content.gsub(/^(\s*)(#\s*include\s+([<"])([^>"]+)[>"])/m) do |match|
        prefix = $1
        include_stmt = $2
        quote_type = $3  # < or "
        header = $4

        # X-macro headers must be inlined every time (not commented out)
        # because they expand differently based on surrounding macro definitions
        if XMACRO_HEADERS.include?(header) || gem_xmacro_path(header, quote_type)
          xmacro_path = XMACRO_HEADERS.include?(header) ?
                        "#{include_dir}/#{header}" : gem_xmacro_path(header, quote_type)
          if File.exist?(xmacro_path)
            xmacro_content = File.read(xmacro_path, mode: "rb")
            "#{prefix}/* Inlined X-macro: #{header} */\n#{xmacro_content}"
          else
            match
          end
        # Opcode headers: re-point the operand-fetch macros to this
        # header's variant (the rest of the header is already in the TU)
        elsif (opcode = opcode_header_name(header, quote_type))
          "#{prefix}#{opcode_macro_reconciliation(opcode)}"
        # Comment out all mruby-related includes and any header already in amalgam
        elsif mruby_header?(header) || header == "mruby.h" ||
           @processed_headers.include?(header) || gem_header_path(header, quote_type)
          "#{prefix}// #{include_stmt} - in amalgam header"
        elsif source_dir && quote_type == '"' && !header.include?("/")
          # Check for local includes like "known_errors_def.cstub"
          local_path = "#{source_dir}/#{header}"
          if File.exist?(local_path)
            local_content = File.read(local_path, mode: "rb")
            "#{prefix}/* Inlined: #{header} */\n#{local_content}"
          else
            match
          end
        else
          match
        end
      end
    end

    # ========== Content Transformation ==========

    # A C comment that ends at its own */ — unlike /\*.*?\*/m it cannot
    # stretch across code under backtracking, which would let a guard-less
    # header with a #ifndef further down be misdetected as guarded.
    C_COMMENT = /\/\*(?:[^*]|\*(?!\/))*\*\//

    def extract_include_guard(content)
      # Match #ifndef GUARD_NAME at start of file (after comments)
      if content =~ /\A(?:#{C_COMMENT}\s*|\/\/[^\n]*\n)*\s*#ifndef\s+(\w+)\s*\n\s*#define\s+\1/
        $1
      end
    end

    def strip_include_guard(content, guard)
      return content unless guard

      # Remove opening #ifndef GUARD but KEEP #define GUARD (needed for #ifdef checks)
      content = content.sub(/\A((?:#{C_COMMENT}\s*|\/\/[^\n]*\n)*\s*)#ifndef\s+#{guard}\s*\n/, '\1')

      # Remove closing #endif (any comment is ok, guard name may not match exactly)
      content = content.sub(/\n#endif\s*(?:\/\*[^*]*\*\/|\/\/[^\n]*)?\s*\z/m, "\n")

      content
    end

    def transform_includes(content, inline: false)
      # Match both "#include" and "# include" (preprocessor allows spaces)
      # Only match includes at the start of a line (real preprocessor directives)
      content.gsub(/^(\s*)(#\s*include\s+([<"])([^>"]+)[>"])/m) do |match|
        prefix = $1
        include_stmt = $2
        quote_type = $3
        header = $4

        if (xmacro_path = gem_xmacro_path(header, quote_type))
          # X-macro tables expand differently at each include site
          "#{prefix}/* Inlined X-macro: #{header} */\n" +
            File.read(xmacro_path, mode: "rb")
        elsif already_included?(header)
          # Keep original whitespace, comment out the include
          "#{prefix}// #{include_stmt} - in amalgam"
        elsif inline && mruby_header?(header)
          # Recursively inline this header
          "#{prefix}#{inline_header(header)}"
        elsif (gem_path = gem_header_path(header, quote_type))
          # Gem-local header (e.g. mruby-compiler's mrc_common.h or its
          # vendored prism.h). Inline it at the first include site; later
          # occurrences are commented out via already_included?.
          if inline
            "#{prefix}#{inline_gem_header(header, gem_path)}"
          else
            "#{prefix}// #{include_stmt} - in amalgam (gem header)"
          end
        else
          match
        end
      end
    end

    def already_included?(header)
      # Check if header was already processed
      # Only use end_with? matching for mruby headers to avoid matching
      # system headers like <time.h> against mruby/time.h
      if mruby_header?(header)
        @processed_headers.any? { |h| h == header || h.end_with?("/#{header}") }
      else
        @processed_headers.include?(header)
      end
    end

    def mruby_header?(header)
      # Check if this is an mruby header that should be inlined/transformed
      header == "mruby.h" || header.start_with?("mruby/") ||
        %w[mrbconf.h boxing_nan.h boxing_word.h boxing_no.h common.h object.h platform.h value_array.h].include?(header)
    end

    def inline_header(header)
      # Find the full path for this header
      if header == "mruby.h" || header == "mrbconf.h" || header.start_with?("mruby/")
        full_header = header
        # Check both source include dir and build include dir (for generated headers)
        path = "#{include_dir}/#{header}"
        path = "#{build_include_dir}/#{header}" unless File.exist?(path)
      else
        # Relative includes like "boxing_word.h" -> "mruby/boxing_word.h"
        full_header = "mruby/#{header}"
        path = "#{include_dir}/#{full_header}"
        path = "#{build_include_dir}/#{full_header}" unless File.exist?(path)
      end

      return "/* #{header} - not found */" unless File.exist?(path)

      # Mark as processed to avoid infinite recursion
      @processed_headers << header
      @processed_headers << full_header

      content = File.read(path, mode: "rb")
      guard = extract_include_guard(content)

      if guard && @processed_guards[guard]
        return "/* #{header} - already included */"
      end
      @processed_guards[guard] = true if guard

      content = strip_include_guard(content, guard) if guard
      content = transform_includes(content, inline: true)

      "\n/* ======== #{full_header} (inlined) ======== */\n#{content}"
    end

    # Inline a gem-provided header at its include site, recursively
    # transforming its own includes.
    def inline_gem_header(header, path)
      content = File.read(path, mode: "rb")
      guard = extract_include_guard(content)

      if guard && @processed_guards[guard]
        return "/* #{header} - already included */"
      end
      @processed_guards[guard] = true if guard
      @processed_headers << header unless @processed_headers.include?(header)

      content = strip_include_guard(content, guard) if guard
      content = transform_includes(content, inline: true)

      "\n/* ======== #{header} (inlined) ======== */\n#{content}"
    end
  end
end
