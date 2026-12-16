# Every target first, before `build.objects` below resolves a rule: the
# products of one target reach the objects of another (a build reaches the
# mrbc build it generated), and a rule resolved for those objects must see
# the same include paths as the compile that follows it.
MRuby.each_target do |build|
  include_dir = "#{build.build_dir}/include"
  build.compilers.each{|c| c.include_paths << include_dir}
  build.gems.each{|gem| gem.compilers.each{|c| c.include_paths << include_dir}}
end

# `all` waits on `gensym` whether or not a build below adds a table to it.
task :gensym

MRuby.each_target do |build|
  # `id.h` numbers the symbols in the order `table.h` lists them, and
  # `symbol.c` compiles `table.h` in: the two headers are one artifact, and
  # libmruby is its reader. A build with `disable_libmruby` builds no
  # `symbol.c`; it builds `mrbc` from the compiler gem's objects, which are
  # compiled without `mruby.h` (`MRB_NO_GEMS` keeps `MRC_TARGET_MRUBY` off), so
  # a table written for it has no reader, and preprocessing every core source
  # to write it is work for nothing.
  next unless build.libmruby_enabled?

  presym = build.presym

  objects = build.objects
  ppps = objects.map { |obj| obj.ext(build.exts.presym_preprocessed) }.select do |ppp|
    Rake.application.lookup(ppp) || Rake.application.enhance_with_matching_rule(ppp)
  end

  # The preprocessed files in the layers `MRuby::Presym#scan_layers` numbers
  # them by: the core, then each gem in the order the build lists them (the
  # order the config names them in, a dependency before what depends on it),
  # then the loader of the gems, which names them all. A symbol's number
  # depends on the layers before its own, so what changes most often comes
  # last: a gem the config adds at its end takes the layer after every other
  # gem, and the core never sees a gem at all. (The test sources are not
  # here: they are no product's prerequisite when this runs, and are not
  # scanned.)
  obj_ext = build.exts.object
  gem_init = "#{build.build_dir}/mrbgems/gem_init#{obj_ext}"
  by_gem = ppps.group_by do |ppp|
    obj = ppp.ext(obj_ext)
    gem = build.gems.detect { |g| obj.start_with?("#{g.build_dir}/") }
    gem || (obj == gem_init ? :gem_init : :core)
  end
  layers = [by_gem[:core], *build.gems.map { |gem| by_gem[gem] }, by_gem[:gem_init]].compact

  presym_task = file presym.list_path => ppps do
    presyms = presym.scan_layers(layers)
    current_presyms = presym.read_list if File.exist?(presym.list_path)
    if presyms != current_presyms
      mkdir_p presym.header_dir
      %w[id table].each do |type|
        presym.send("write_#{type}_header", presyms)
      end
      presym.write_list(presyms)
    elsif presym.names_changed?
      # Same symbols, other macro names (OPERATORS or SYMBOL_TO_MACRO in
      # lib/mruby/presym.rb changed): `id.h` is written again from the list.
      # `table.h` does not name the macros and is left alone.
      mkdir_p presym.header_dir
      presym.write_id_header(presyms)
      presym.write_table_header(presyms) unless presym.table_header_current?
    elsif !presym.headers_exist?
      # The headers are made from the list, so a header that is gone, or a
      # `table.h` in an older layout, is written again from the list as it
      # stands. The list itself is left alone: its timestamp is what every
      # object depends on, and nothing about the symbols changed. Only that
      # header is written, since a new `id.h` recompiles every object that
      # includes it.
      mkdir_p presym.header_dir
      presym.write_id_header(presyms) unless File.exist?(presym.id_header_path)
      presym.write_table_header(presyms) unless presym.table_header_current?
    end
    presym.write_layers(layers)
    presym.write_names
  end

  # The list is the file of the task above, so Rake runs it only when a
  # preprocessed file is newer than the list. The headers are made from the
  # list, so a header that is gone needs the task too, with the list as it
  # is; and so do layers other than the ones the list was made from, since
  # a file that left the build or a layer that moved is newer than nothing;
  # and so do macro names other than the ones `id.h` was written with.
  presym_task.define_singleton_method :needed? do
    super() || !presym.headers_exist? || presym.layers_changed?(layers) || presym.names_changed?
  end

  # Don't directly write dependency tasks in the "task" arguments.
  # The rake system tracks dependencies recursively
  # (see Rake::Task#all_prerequisite_tasks and #collect_prerequisites).
  # Therefore, indirect dependencies from ".o" to ".pi" must be eliminated.
  # ref. https://github.com/mruby/mruby/issues/6721
  # This task acts a proxy-like for the "presym.list_path" task.
  presym_proxy = task "gensym:update:#{build.name}" do
    presym_task.invoke
  end

  # Override the "timestamp" method to reflect the presym file.
  presym_proxy.define_singleton_method :timestamp do
    presym_task.timestamp
  end

  # Ensure .o files depend on presym headers being generated.
  # This is critical when a build's .o files are compiled during another
  # build's presym scanning chain (before :gensym completes), e.g.:
  #   - internal sub-builds (mrbc) triggered by their parent build
  #   - the mrbc build generated for a cross build that has none to borrow
  objects.each do |obj|
    file obj => presym_proxy
  end

  task gensym: presym.list_path
end
