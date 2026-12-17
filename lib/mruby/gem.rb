require 'forwardable'
require 'rbconfig'
autoload :TSort, 'tsort'
autoload :Shellwords, 'shellwords'

module MRuby
  module Gem
    class << self
      attr_accessor :current
    end

    class Specification
      include Rake::DSL
      extend Forwardable
      def_delegators :@build, :filename, :objfile, :libfile, :exefile

      attr_accessor :name, :dir, :build
      alias mruby build
      attr_accessor :build_config_initializer

      attr_accessor :version
      attr_accessor :description, :summary
      attr_accessor :homepage
      attr_accessor :licenses, :authors
      alias :license= :licenses=
      alias :author= :authors=

      attr_accessor :rbfiles, :objs
      attr_reader :port_objs, :port_dir
      attr_accessor :port_include_dir
      attr_writer :test_objs, :test_rbfiles
      attr_accessor :test_args, :test_preload

      attr_accessor :bins

      attr_accessor :requirements
      attr_reader :dependencies, :conflicts

      attr_accessor :export_include_paths

      attr_reader :generate_functions
      attr_writer :skip_test
      # true: left out of mrb_open(), initialized by mrb_gem_init_by_name()
      attr_accessor :lazy_init

      attr_block MRuby::Build::COMMANDS

      def initialize(name, &block)
        @name = name
        @initializer = block
        @post_user_config = nil
        @version = "0.0.0"
        @dependencies = []
        @conflicts = []
        @lazy_init = false
        MRuby::Gem.current = self
      end

      def setup
        return if defined?(@bins)  # return if already set up

        MRuby::Gem.current = self
        reset_commands # for backward compatibility, reset the commands from the beginning.
        @build_settings = nil

        @rbfiles = Dir.glob("#{@dir}/mrblib/**/*.rb").sort
        @objs = srcs_to_objs("src")

        # Add platform-specific sources from the first matching
        # ports/<name>/ directory.  effective_ports is a fallback
        # chain: later names act as defaults for gems that don't ship
        # a port for the earlier names.  These objs are tracked
        # separately so List#resolve_external_hal! can drop them when
        # an external HAL provider (gem named hal-<short>-*) is loaded.
        #
        # The port's include/ is an include path for the gem's own sources
        # and for any gem that depends on it: a port declares what it
        # implements in a header there, and the gem's HAL header reads it.
        # Anything else under ports/<name>/ is the port's own, seen by its
        # sources alone, as src/ is to the gem.
        @port_objs = []
        @port_dir = nil
        @port_include_dir = nil
        build.effective_ports.each do |port|
          port_dir = "#{@dir}/ports/#{port}"
          if File.directory?(port_dir)
            @port_objs = srcs_to_objs("ports/#{port}")
            @objs += @port_objs
            @port_dir = port_dir
            port_include = "#{port_dir}/include"
            @port_include_dir = port_include if File.directory?(port_include)
            break
          end
        end

        @test_preload = nil # 'test/assert.rb'
        @test_args = {}
        @skip_test = false

        @bins = []
        @cdump = true

        @requirements = []
        @export_include_paths = []
        # Headers in include/ are for inter-gem use only
        # Headers in include/export/ are exported to external users via mruby-config
        export_dir = "#{dir}/include/export"
        @export_include_paths << export_dir if File.directory?(export_dir)

        instance_eval(&@initializer)

        @generate_functions = !(@rbfiles.empty? && @objs.empty?)
        @objs << objfile("#{build_dir}/gem_init") if @generate_functions

        if !name || !licenses || !authors
          fail "#{name || dir} required to set name, license(s) and author(s)"
        end

        build.libmruby_objs << @objs

        instance_eval(&@build_config_initializer) if @build_config_initializer
        instance_eval(&@post_user_config) if @post_user_config

        repo_url = build.gem_dir_to_repo_url[dir]
        build.locks[repo_url]['version'] = version if repo_url
      end

      def skip_test?
        @skip_test
      end

      # The headers the selected port exports, by the names a source includes
      # them under.  With no port selected, everything any bundled port
      # exports: a provider standing in for all of them answers for all.
      def port_exported_headers
        roots = @port_dir ? ["#{@port_dir}/include"] : Dir.glob("#{@dir}/ports/*/include")
        roots.flat_map { |r| Dir.glob("#{r}/**/*.h").map { |h| h.sub("#{r}/", "") } }.uniq.sort
      end

      def setup_compilers
        (core? ? [@cc, *(@cxx if build.cxx_exception_enabled?)] : compilers).each do |compiler|
          compiler.define_rules build_dir, @dir, @build.exts.presym_preprocessed
          compiler.define_rules build_dir, @dir, @build.exts.object
          compiler.defines << %Q[MRBGEM_#{funcname.upcase}_VERSION=#{version}]
          compiler.include_paths << "#{@dir}/include" if File.directory? "#{@dir}/include"
          compiler.include_paths << @port_include_dir if @port_include_dir
        end

        define_gem_init_builder if @generate_functions
      end

      def for_windows?
        if build.kind_of?(MRuby::CrossBuild)
          return %w(x86_64-w64-mingw32 i686-w64-mingw32).include?(build.host_target)
        elsif build.kind_of?(MRuby::Build)
          # Ask the Ruby running the build, not the file system: a
          # one-letter directory under / (a container's `/w`) is no sign
          # of Windows. These are the names mruby-io checked before this
          # helper existed; Cygwin's compiler does not define _WIN32.
          return RbConfig::CONFIG['host_os'].match?(/mswin|mingw|msys/)
        end
        return false
      end

      def disable_cdump
        @cdump = false
      end

      def cdump?
        @cdump
      end

      def core?
        @dir.start_with?("#{MRUBY_ROOT}/mrbgems/")
      end

      def bin?
        @bins.size > 0
      end

      def add_dependency(name, *requirements)
        default_gem = requirements.last.kind_of?(Hash) ? requirements.pop : nil
        requirements = ['>= 0.0.0'] if requirements.empty?
        requirements.flatten!
        @dependencies << {:gem => name, :requirements => requirements, :default => default_gem}
      end

      def add_test_dependency(*args)
        add_dependency(*args) if build.test_enabled? || build.bintest_enabled?
      end

      def add_conflict(name, *req)
        @conflicts << {:gem => name, :requirements => req.empty? ? nil : req}
      end

      def build_dir
        "#{build.build_dir}/mrbgems/#{name}"
      end

      def test_rbireps
        "#{build_dir}/gem_test.c"
      end

      def test_objs
        @test_objs ||= srcs_to_objs("test")
      end

      def test_rbfiles
        @test_rbfiles ||= Dir["#{@dir}/test/**/*.rb"].sort!
      end

      def search_package(name, version_query=nil)
        package_query = name
        package_query += " #{version_query}" if version_query
        _pp "PKG-CONFIG", package_query
        escaped_package_query = Shellwords.escape(package_query)
        if system("pkg-config --exists #{escaped_package_query}")
          cc.flags += [`pkg-config --cflags #{escaped_package_query}`.strip]
          cxx.flags += [`pkg-config --cflags #{escaped_package_query}`.strip]
          linker.flags_before_libraries += [`pkg-config --libs #{escaped_package_query}`.strip]
          true
        else
          false
        end
      end

      def funcname
        @funcname ||= @name.tr('-', '_')
      end

      def compilers
        MRuby::Build::COMPILERS.map do |c|
          instance_variable_get("@#{c}")
        end
      end

      # The order of this list is the order of the members in `libmruby.a`.
      # A glob of several extensions hands back one extension after another,
      # and the sorting inside each of them is a default of `Dir` and not
      # something asked for, so the order is settled here: the same sources
      # then make the same archive, wherever it is built.
      def srcs_to_objs(src_dir_from_gem_dir)
        exts = compilers.flat_map{|c| c.source_exts} * ","
        Dir["#{@dir}/#{src_dir_from_gem_dir}/*{#{exts}}"].sort.map do |f|
          objfile(f.relative_path_from(@dir).to_s.pathmap("#{build_dir}/%X"))
        end
      end

      # Register a block that runs after the user's `build.gem` block has
      # been processed.  Intended for gem authors to fill in defaults that
      # depend on user-supplied configuration (e.g. auto-detect a library
      # only if the user didn't specify which to use).
      #
      # Initialization order:
      #   1. block in `MRuby::Gem::Specification.new` (gem author)
      #   2. block in `build.gem` (user's build_config)
      #   3. block in `post_user_config` (gem author, this hook)
      def post_user_config(&block)
        @post_user_config = block
      end

      def build_settings(&blk)
        @build_settings = blk
      end

      def setup_build
        if @build_settings
          # by this point, build.cc or other commands may have been modified.
          # therefore, reset the commands again before calling build_settings.
          reset_commands
          @build_settings.call(self)
        end
      end

      def define_gem_init_builder
        fname = "#{build_dir}/gem_init.c"
        generated_file fname, [build.mrbcfile, __FILE__] + [rbfiles].flatten, inputs: [cdump?, *objs] do |f|
          _pp "GEN", fname.relative_path
          generate_gem_init(f)
        end
      end

      def generate_gem_init(f)
        print_gem_init_header f
        unless rbfiles.empty?
          opts = {cdump: cdump?, static: true}
          if cdump?
            build.mrbc.run f, rbfiles, "gem_mrblib_#{funcname}_proc", **opts
          else
            build.mrbc.run f, rbfiles, "gem_mrblib_irep_#{funcname}", **opts
          end
        end
        f.puts %Q[void mrb_#{funcname}_gem_init(mrb_state *mrb);]
        f.puts %Q[void mrb_#{funcname}_gem_final(mrb_state *mrb);]
        f.puts %Q[]
        f.puts %Q[void GENERATED_TMP_mrb_#{funcname}_gem_init(mrb_state *mrb) {]
        f.puts %Q[  gem_mrblib_#{funcname}_proc_init_syms(mrb);] if !rbfiles.empty? && cdump?
        f.puts %Q[  mrb_#{funcname}_gem_init(mrb);] if objs != [objfile("#{build_dir}/gem_init")]
        unless rbfiles.empty?
          if cdump?
            f.puts %Q[  mrb_load_proc(mrb, gem_mrblib_#{funcname}_proc);]
          else
            f.puts %Q[  mrb_load_irep(mrb, gem_mrblib_irep_#{funcname});]
          end
        end
        f.puts %Q[}]
        f.puts %Q[]
        f.puts %Q[void GENERATED_TMP_mrb_#{funcname}_gem_final(mrb_state *mrb) {]
        f.puts %Q[  mrb_#{funcname}_gem_final(mrb);] if objs != [objfile("#{build_dir}/gem_init")]
        f.puts %Q[}]
      end # generate_gem_init

      def print_gem_comment(f)
        f.puts %Q[/*]
        f.puts %Q[ * This file is loading the irep]
        f.puts %Q[ * Ruby GEM code.]
        f.puts %Q[ *]
        f.puts %Q[ * This file was generated by mruby/#{__FILE__.relative_path_from(MRUBY_ROOT)}.]
        f.puts %Q[ *]
        f.puts %Q[ * IMPORTANT:]
        f.puts %Q[ *   This file was generated!]
        f.puts %Q[ *   All manual changes will get lost.]
        f.puts %Q[ */]
      end

      def print_gem_init_header(f)
        print_gem_comment(f)
        if rbfiles.empty?
          f.puts %Q[#include <mruby.h>]
        else
          f.puts %Q[#include <stdlib.h>]
          unless cdump?
            f.puts %Q[#include <mruby.h>]
            f.puts %Q[#include <mruby/proc.h>]
          end
        end
      end

      def print_gem_test_header(f)
        print_gem_comment(f)
        f.puts %Q[#include <stdio.h>]
        f.puts %Q[#include <stdlib.h>]
        f.puts %Q[#include <mruby.h>]
        f.puts %Q[#include <mruby/irep.h>]
        f.puts %Q[#include <mruby/variable.h>]
        f.puts %Q[#include <mruby/hash.h>] unless test_args.empty?
      end

      def custom_test_init?
        !test_objs.empty?
      end

      def version_ok?(req_versions)
        req_versions.map do |req|
          cmp, ver = req.split
          cmp_result = Version.new(version) <=> Version.new(ver)
          case cmp
          when '=' then cmp_result == 0
          when '!=' then cmp_result != 0
          when '>' then cmp_result == 1
          when '<' then cmp_result == -1
          when '>=' then cmp_result >= 0
          when '<=' then cmp_result <= 0
          when '~>'
            Version.new(version).twiddle_wakka_ok?(Version.new(ver))
          else
            fail "Comparison not possible with '#{cmp}'"
          end
        end.all?
      end

      def each_header_files(&block)
        return to_enum(__method__) unless block

        self.export_include_paths.flatten.uniq.compact.each do |dir|
          Find.find(dir) do |d|
            next unless File.file? d
            yield d
          end
        end

        self
      end

      private def reset_commands
        MRuby::Build::COMMANDS.each do |command|
          instance_variable_set("@#{command}", @build.send(command).clone)
        end
        @linker.run_attrs.each(&:clear)
      end
    end # Specification

    class Version
      include Comparable
      include Enumerable

      def <=>(other)
        ret = 0
        own = to_enum

        other.each do |oth|
          begin
            ret = own.next <=> oth
          rescue StopIteration
            ret = 0 <=> oth
          end

          break unless ret == 0
        end

        ret
      end

      # ~> compare algorithm
      #
      # Example:
      #    ~> 2     means >= 2.0.0 and < 3.0.0
      #    ~> 2.2   means >= 2.2.0 and < 3.0.0
      #    ~> 2.2.2 means >= 2.2.2 and < 2.3.0
      def twiddle_wakka_ok?(other)
        gr_or_eql = (self <=> other) >= 0
        still_major_or_minor = (self <=> other.skip_major_or_minor) < 0
        gr_or_eql and still_major_or_minor
      end

      def skip_major_or_minor
        a = @ary.dup
        a << 0 if a.size == 1 # ~> 2 can also be represented as ~> 2.0
        a.slice!(-1)
        a[-1] = a[-1].succ
        a
      end

      def initialize(str)
        @str = str
        @ary = @str.split('.').map(&:to_i)
      end

      def each(&block); @ary.each(&block); end
      def [](index); @ary[index]; end
      def []=(index, value)
        @ary[index] = value
        @str = @ary.join('.')
      end
      def slice!(index)
        @ary.slice!(index)
        @str = @ary.join('.')
      end
    end # Version

    class List
      include Enumerable

      def initialize
        @ary = []
        @removed = []
      end

      def each(&b)
        @ary.each(&b)
        self
      end

      def [](name)
        @ary.detect {|g| g.name == name}
      end

      def <<(gem)
        unless @ary.detect {|g| g.dir == gem.dir }
          @ary << gem
        else
          # GEM was already added to this list
        end
        self
      end

      # Remove the gem named +name+ and return it.  Naming a gem that
      # is not in this build is a typo, not a no-op, so this fails;
      # use +reject!+ when a predicate matching nothing is acceptable.
      #
      # A gem another gem declares as a dependency comes back during
      # dependency resolution; setup_dependencies says so when it does.
      def delete(name)
        gem = self[name]
        fail "Can't remove gem '#{name}'; it is not in this build" unless gem
        @ary.delete(gem)
        @removed << name
        gem
      end

      # Remove every gem for which the block returns true.  Returns
      # nil when nothing was removed, like Array#reject!.
      def reject!(&block)
        gone = @ary.select(&block)
        return nil if gone.empty?
        @ary -= gone
        @removed.concat(gone.map(&:name))
        self
      end

      def empty?
        @ary.empty?
      end

      def default_gem_params dep
        if dep[:default]; dep
        elsif File.exist? "#{MRUBY_ROOT}/mrbgems/#{dep[:gem]}" # check core
          { :gem => dep[:gem], :default => { :core => dep[:gem] } }
        else # fallback to mgem-list
          { :gem => dep[:gem], :default => { :mgem => dep[:gem] } }
        end
      end

      def setup(build)
        gemset = nil
        begin
          gemset_prev = gemset
          self.each(&:setup)
          gemset = self.setup_dependencies(build).keys.sort
        end until gemset == gemset_prev
        resolve_external_hal!
      end

      # A gem named `hal-<short>-<conf>` is treated as the external
      # HAL provider for the gem whose name's last `-`-separated
      # segment is <short> (e.g., hal-task-glib provides the HAL for
      # mruby-task).  The target gem's ports/* sources are dropped
      # from its object list, and the provider's include/ takes the
      # port's include/ place on every include path the port's would
      # have been on: the matching gem supplies the implementation and
      # the declarations that go with it, whether or not a bundled port
      # matched this build.  Two or more matches is a build error, and
      # so is a provider that leaves out a header the port it replaces
      # exports, since the target's HAL header includes that header by
      # name and no build could then find it.
      def resolve_external_hal!
        each do |target|
          next unless File.directory?("#{target.dir}/ports")
          short = target.name.split('-').last
          pattern = /\Ahal-#{Regexp.escape(short)}-.+\z/
          overriders = select { |g| g != target && g.name =~ pattern }
          if overriders.empty?
            # A port that exports headers is one the gem's sources include,
            # so without one the build would stop on a missing header.
            if !target.port_dir && !target.port_exported_headers.empty?
              ports = Dir.glob("#{target.dir}/ports/*/").map { |d| File.basename(d) }.sort
              fail "'#{target.name}' needs a port, and build '#{target.build.name}' " +
                   "selects none it ships (#{ports.join(', ')}); " +
                   "set one with conf.ports, e.g. conf.ports :#{ports.first}"
            end
            next
          end
          if overriders.size > 1
            fail "Multiple HAL providers for '#{target.name}': " +
                 overriders.map(&:name).join(", ")
          end
          provider = overriders.first
          provider_include = "#{provider.dir}/include"
          missing = target.port_exported_headers.reject { |h| File.exist?("#{provider_include}/#{h}") }
          unless missing.empty?
            fail "HAL provider '#{provider.name}' for '#{target.name}' does not export " +
                 missing.join(", ") + ", which the port it replaces does"
          end
          target.objs.reject! { |o| target.port_objs.include?(o) }
          target.port_include_dir = provider_include
        end
      end

      # A header a port exports is included by name, and the name is
      # searched on the include path of every gem that depends on the
      # port's gem, where the other dependencies' headers sit too.  So a
      # name a port exports is its gem's alone: another gem exporting the
      # same one, from its include/ or from its port, is a build error
      # rather than whichever file the compiler happens to find first,
      # and so is a gem whose own include/ exports a name its port does.
      def check_exported_header_names
        owners = Hash.new { |h, k| h[k] = [] }
        each do |g|
          roots = ["#{g.dir}/include", g.port_include_dir].compact.uniq
          roots.select { |d| File.directory?(d) }.each do |root|
            Dir.glob("#{root}/**/*.h").each do |path|
              owners[path.sub("#{root}/", "")] << [g, root]
            end
          end
        end
        each do |g|
          next unless g.port_include_dir
          Dir.glob("#{g.port_include_dir}/**/*.h").each do |path|
            name = path.sub("#{g.port_include_dir}/", "")
            others = owners[name].reject { |_, root| root == g.port_include_dir }
            next if others.empty?
            also = others.sort_by { |og, _| og == g ? 0 : 1 }.map do |og, root|
              next "again from #{root.relative_path}" if og == g
              "so does '#{og.name}' from #{root.relative_path}"
            end
            fail "'#{g.name}' exports #{name} from " +
                 "#{g.port_include_dir.relative_path}, and #{also.join(", ")}"
          end
        end
      end

      def setup_dependencies(build)
        gem_table = each_with_object({}) { |spec, h| h[spec.name] = spec }

        default_gems = {}
        each do |g|
          g.dependencies.each do |dep|
            default_gems[dep[:gem]] ||= default_gem_params(dep).merge(:required_by => g.name)
          end
        end

        until default_gems.empty?
          def_name, def_gem = default_gems.shift
          next if gem_table[def_name]

          # The build config asked for this one to go, but a gem that
          # stayed cannot be built without it.  Say so rather than
          # letting the removal look like it took.
          warn "gem '#{def_name}' can't be removed; #{def_gem[:required_by]} depends on it" if
            @removed.include?(def_name)

          spec = gem_table[def_name] = build.gem(def_gem[:default])
          fail "Invalid gem name: #{spec.name} (Expected: #{def_name})" if spec.name != def_name
          spec.setup

          spec.dependencies.each do |dep|
            default_gems[dep[:gem]] ||= default_gem_params(dep).merge(:required_by => spec.name)
          end
        end

        gem_table
      end

      def generate_gem_table(build)
        gem_table = setup_dependencies(build)

        each do |g|
          g.dependencies.each do |dep|
            name = dep[:gem]
            req_versions = dep[:requirements]
            dep_g = gem_table[name]

            # check each GEM dependency against all available GEMs
            if dep_g.nil?
              fail "The GEM '#{g.name}' depends on the GEM '#{name}' but it could not be found"
            end
            unless dep_g.version_ok? req_versions
              fail "#{name} version should be #{req_versions.join(' and ')} but was '#{dep_g.version}'"
            end
            # A gem initialized in mrb_open() runs its init before any lazy
            # gem is there: its dependencies have to be in the boot table too.
            if dep_g.lazy_init && !g.lazy_init
              fail "The GEM '#{g.name}' is initialized at boot but depends on the GEM '#{name}', which has lazy_init; mark '#{g.name}' lazy too or make '#{name}' eager"
            end
          end

          cfls = g.conflicts.select { |c|
            cfl_g = gem_table[c[:gem]]
            cfl_g and cfl_g.version_ok?(c[:requirements] || ['>= 0.0.0'])
          }.map { |c| "#{c[:gem]}(#{gem_table[c[:gem]].version})" }
          fail "Conflicts of gem `#{g.name}` found: #{cfls.join ', '}" unless cfls.empty?
        end

        gem_table
      end

      def tsort_dependencies ary, table, all_dependency_listed = false
        unless all_dependency_listed
          left = ary.dup
          until left.empty?
            v = left.pop
            table[v].dependencies.each do |dep|
              left.push dep[:gem]
              ary.push dep[:gem]
            end
          end
        end

        ary.uniq!
        table.instance_variable_set :@root_gems, ary
        class << table
          include TSort
          def tsort_each_node(&b)
            @root_gems.each(&b)
          end

          def tsort_each_child(n, &b)
            fetch(n).dependencies.each do |v|
              b.call v[:gem]
            end
          end
        end

        begin
          table.tsort.map { |v| table[v] }
        rescue TSort::Cyclic => e
          fail "Circular mrbgem dependency found: #{e.message}"
        end
      end

      def check(build)
        gem_table = generate_gem_table build

        @ary = tsort_dependencies gem_table.keys, gem_table, true

        check_exported_header_names
        each(&:setup_build)
        each(&:setup_compilers)

        each do |g|
          import_include_paths(g)
        end
      end

      def import_include_paths(g)
        gem_table = each_with_object({}) { |spec, h| h[spec.name] = spec }

        g.dependencies.each do |dep|
          dep_g = gem_table[dep[:gem]]
          # We can do recursive call safely
          # as circular dependency has already detected in the caller.
          import_include_paths(dep_g)

          # Add dependency's include/ to compiler paths (for inter-gem use),
          # and its port's include/ with it: a HAL header the dependency
          # exports reads the port's feature header, so a gem that includes
          # the one has to find the other.
          dep_include = "#{dep_g.dir}/include"
          [dep_include, dep_g.port_include_dir].compact.each do |inc|
            next unless File.directory?(inc)
            g.compilers.each do |compiler|
              compiler.include_paths << inc
              compiler.include_paths.uniq!
            end
          end

          # Propagate any explicitly set export_include_paths
          dep_g.export_include_paths.uniq!
          g.compilers.each do |compiler|
            compiler.include_paths += dep_g.export_include_paths
            g.export_include_paths += dep_g.export_include_paths
            compiler.include_paths.uniq!
            g.export_include_paths.uniq!
          end
        end
      end

      def linker_attrs(gem=nil)
        # A gem that puts no object in libmruby.a contributes nothing to a link
        # of it, so its linker options are its own binary's alone; ref #5210.
        # One that does put objects there needs its options wherever libmruby.a
        # is linked, whether or not it builds a binary as well.
        gems = self.reject{|g| g.bin? && g.objs.empty?}
        gems << gem unless gem.nil? || gems.include?(gem)
        gems.map{|g| g.linker.run_attrs}.transpose
      end
    end # List
  end # Gem

  GemBox = Object.new
  class << GemBox
    attr_accessor :path

    def new(&block); block.call(self); end
    def config=(obj); @config = obj; end
    def gem(gemdir, &block); @config.gem(gemdir, &block); end
    def gembox(gemfile); @config.gembox(gemfile); end
  end # GemBox
end # MRuby
