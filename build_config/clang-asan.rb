# Address/Undefined sanitizer build in a dedicated build directory
# (build/clang-asan) so it does not clobber a normal host build.
MRuby::Build.new('clang-asan') do |conf|
  conf.toolchain :clang
  # include the GEM box
  conf.gembox 'full-core'

  # Turn on `enable_debug` for better debugging
  conf.enable_sanitizer "address,undefined"
  # macOS's 8 MiB default stack overflows in deeply nested codegen() recursion
  # once AddressSanitizer pads stack frames at -O0.
  conf.linker.flags << '-Wl,-stack_size,0x1000000' if RUBY_PLATFORM.include?('darwin')
  conf.enable_debug
  conf.enable_bintest
  conf.enable_test
end
