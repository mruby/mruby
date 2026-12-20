MRuby::Gem::Specification.new('mruby-compiler') do |spec|
  spec.cc.limit_optimization(2)
  spec.license = 'MIT'
  spec.author  = 'mruby and PicoRuby developers'
  spec.summary = 'mruby compiler using Prism'

  prism_dir = "#{dir}/vendor/prism"
  prism_templates_dir = "#{prism_dir}/templates"

  cc.include_paths << "#{dir}/include"
  cc.include_paths << "#{build.build_root}/prism/include"
  cc.include_paths << "#{prism_dir}/include"

  cc.defines.flatten!
  cc.defines << 'PRISM_XALLOCATOR'
  # Prism is a recursive-descent parser and mruby has no machine-stack-overflow
  # backstop, so its default nesting cap of 10000 overflows the C stack (a
  # crash) before the limit trips -- e.g. an ASan build dies around 400-500
  # deep. Cap nesting to match the codegen's own MRC_CODEGEN_LEVEL_MAX (256):
  # the codegen cannot compile an expression nested deeper than that anyway, so
  # this rejects nothing compilable while staying well below the stack limit.
  # Targets on a tiny stack can lower it; those that raise it must also raise
  # MRC_CODEGEN_LEVEL_MAX and have the C stack to match.
  unless cc.defines.any? { |d| d.match?(/\APRISM_DEPTH_MAXIMUM(=|\z)/) }
    cc.defines << 'PRISM_DEPTH_MAXIMUM=256'
  end
  if cc.defines.include?('PICORB_VM_MRUBY')
    cc.defines << 'MRC_TARGET_MRUBY'
  elsif cc.defines.include?('PICORB_VM_MRUBYC')
    cc.defines << 'MRC_TARGET_MRUBYC'
  elsif !cc.defines.include?('MRB_NO_GEMS')
    cc.defines << 'MRC_TARGET_MRUBY'
  end
  # Prism takes the blocks of its arenas from the mruby state's allocator
  # (see include/prism_xallocator.h). A C++ ABI build takes them from libc:
  # Prism is compiled as C there, and what it must not reach is mrb_malloc(),
  # which raises on failure and would throw through Prism's frames.
  cc.defines << 'MRC_PRISM_LIBC' if build.cxx_abi_enabled?
  cc.defines << 'MRC_DEBUG' if cc.has_define?('MRB_DEBUG')
  unless cc.defines.include?('MRC_DEBUG')
    if cc.has_define?('MRC_PRISM_SERIALIZATION')
      # A build that binds Prism to Ruby keeps the serialization API (the
      # format of Prism::Serialize) and leaves out the rest, as
      # PRISM_BUILD_MINIMAL does.
      cc.defines += %w(PRISM_EXCLUDE_JSON PRISM_EXCLUDE_PRETTYPRINT)
    else
      cc.defines << 'PRISM_BUILD_MINIMAL'
    end
    # Prism's encoding.c does not include prism/excludes.h, so
    # PRISM_BUILD_MINIMAL alone leaves every encoding table in. The empty
    # value matches the definition in excludes.h.
    cc.defines << 'PRISM_ENCODING_EXCLUDE_FULL='
  end
  # PRISM_BUILD_MINIMAL stubs out pm_prettyprint(), so `mruby -v` can only dump
  # the AST where it is compiled in
  cc.defines << 'MRC_DUMP_PRETTY' if cc.defines.include?('MRC_DEBUG')

  # The compiler glue is built as C++ under MRB_USE_CXX_ABI, and mruby.h
  # requires __STDC_LIMIT_MACROS / __STDC_CONSTANT_MACROS before <stdint.h> in
  # C++ mode -- some libc stdint.h (e.g. mingw) only define UINTPTR_MAX and
  # friends when they are set. Define them on the command line so they apply no
  # matter which header pulls in <stdint.h> first.
  if build.cxx_abi_enabled?
    cc.defines += %w(__STDC_LIMIT_MACROS __STDC_CONSTANT_MACROS)
  end

  # Skip the Prism template generation and object registration only when the
  # invocation is purely cleaning. Checking just the first task would also skip
  # it for "rake clean test" (clean followed by a build in one process), which
  # would leave the Prism objects out of objs and break the link.
  # prism:vendor is skipped too, since it is what puts the Prism sources there,
  # and prism:verify, which reads them only to compare.
  next if (Rake.application.top_level_tasks - %w(clean deep_clean prism:vendor prism:verify)).empty?

  prism_template_names = %w[
    ext/prism/api_node.c
    include/prism/ast.h
    include/prism/internal/diagnostic.h
    src/diagnostic.c
    src/json.c
    src/node.c
    src/prettyprint.c
    src/serialize.c
    src/tokens.c
  ]
  # Written where the build writes, not into vendor/prism: a checkout is not
  # the build's to change, and an out-of-source build left it holding the
  # generated sources. `build_root` rather than `build_dir` because every
  # target of the config reads the same ones, the mrbc sub-build included.
  prism_gen_dir = "#{build.build_root}/prism"
  prism_generated_files = prism_template_names.map { |path| "#{prism_gen_dir}/#{path}" }

  # The Prism sources are in the repository (`rake prism:vendor` puts them
  # there). A tree without them is one that cannot build; say which.
  task :prism_sources do
    next if File.exist?("#{prism_dir}/templates/template.rb")
    abort <<~MSG
      mruby-compiler: #{prism_dir} holds no Prism sources. They are part of the
      mruby source tree since Prism stopped being a git submodule; a checkout
      of an older commit fills it with `git submodule update --init`.
    MSG
  end

  task prism_templates: :prism_sources do
    # A Prism upgrade can retire a template (2.1.0 turned include/prism/
    # diagnostic.h into a plain header and generates internal/diagnostic.h
    # instead). The file an earlier build generated from it stays in
    # prism_gen_dir, which the include path searches before the checkout, so
    # it hides the checkout's header of the same name and includes headers
    # that no longer exist. Drop every file there that no template produces.
    Dir.glob("#{prism_gen_dir}/**/*").each do |path|
      next unless File.file?(path)
      FileUtils.rm_f(path) unless prism_generated_files.include?(path)
    end

    missing = prism_generated_files.reject { |path| File.exist?(path) }
    unless missing.empty?
      FileUtils.cd prism_dir do
        prism_template_names.each do |name|
          sh "#{RbConfig.ruby} templates/template.rb #{name} #{prism_gen_dir}/#{name}"
        end
      end
    end

    # The templates write #line directives that name themselves against the
    # root of the prism repository ("prism/templates/..."), a path that
    # resolves to nothing from where mruby compiles: diagnostics point at a
    # file the editor cannot open, and ccache drops its direct mode over the
    # missing dependency. Rewrite the prefix to the name the compile is given
    # for the gem's location, which is the one every other source is named
    # by, and the gem's path where the build compiles by paths.
    prism_compile_dir = build.compile_path(prism_dir)
    prism_generated_files.each do |path|
      source = File.binread(path)
      rewritten = source.gsub(/^(#line \d+ ")prism\//) { "#{$1}#{prism_compile_dir}/" }
      File.binwrite(path, rewritten) unless rewritten == source
    end
  end

  Rake::Task[:prism_templates].invoke

  %w(node prettyprint serialize tokens).each do |name|
    dst = "#{prism_gen_dir}/src/#{name}.c"
    file dst => ["#{prism_templates_dir}/src/#{name}.c.erb", "#{prism_templates_dir}/template.rb"] do
      Rake::Task[:prism_templates].invoke
    end
  end

  # Prism is a vendored C library and must be compiled as C: neither g++ (its
  # generated diagnostic table uses non-trivial designated initializers) nor
  # clang++ (its implicit void* conversions) can build it as C++. In an
  # MRB_USE_CXX_ABI build the rest of mruby compiles as C++, so strip the C++
  # compile flag here to keep these sources on the C compiler, along with any
  # C++ standard a build config added to cc.flags (-std=c++23, /std:c++20),
  # which a C compile refuses, and give back the flags the toolchain keeps
  # for C alone, which enable_cxx_abi took out; mrc_common.h
  # wraps the Prism header in extern "C" so the C++ glue links against them.
  # Prism's allocator is libc there (MRC_PRISM_LIBC), so nothing here reaches
  # a C++-linkage symbol.
  # The compiler is derived when a rule is first resolved (not here) so cc is
  # already fully populated with the build's generated-header include flags.
  #
  # The objects go through the rules like every other object of the gem, so
  # that a change to a Prism header or to the compile flags rebuilds them.
  prism_src_dir = "#{prism_dir}/src"
  prism_obj_dir = "#{build_dir}/lib"
  prism_cc = nil
  prism_compiler = lambda do
    prism_cc ||= if build.cxx_abi_enabled?
      cc.clone.tap do |c|
        cxx_std = /(?:\A|\s)(?:-std=(?:c|gnu)\+\+|\/std:c\+\+)\S*/
        flags = cc.flags.flatten - [cc.cxx_compile_flag].flatten
        flags = flags.map { |f| f.gsub(cxx_std, '') }.reject { |f| f.strip.empty? }
        c.flags = cc.cxx_invalid_flags.flatten + flags
        c.defines = cc.defines
      end
    else
      cc
    end
  end
  # Both source trees map to the same object names, and a rule is taken by
  # the first source that exists, so the generated tree comes first. A
  # checkout that once ran Prism's own make holds the generated sources in
  # place too (ignored by git, from the Prism of that time); with the rules
  # the other way round those stale files would be compiled instead of the
  # ones prism_templates wrote, against the headers of the current Prism.
  prism_gen_src_dir = "#{prism_gen_dir}/src"
  cc.define_rules(prism_obj_dir, prism_gen_src_dir, &prism_compiler)
  cc.define_rules(prism_obj_dir, prism_src_dir, &prism_compiler)
  # Not the sources the templates write: a tree that once ran Prism's own
  # make holds stale ones in place, which the build is not the one to delete.
  prism_gen_srcs = prism_template_names.grep(%r{\Asrc/.*\.c\z}).map { |path| "#{prism_dir}/#{path}" }
  prism_srcs = Dir.glob("#{prism_src_dir}/**/*.c") - prism_gen_srcs
  prism_srcs.each do |src|
    objs << objfile(src.relative_path_from(prism_src_dir).pathmap("#{prism_obj_dir}/%X"))
  end
  Dir.glob("#{prism_gen_src_dir}/**/*.c").each do |src|
    objs << objfile(src.relative_path_from(prism_gen_src_dir).pathmap("#{prism_obj_dir}/%X"))
  end
end
