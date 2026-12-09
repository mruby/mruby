require 'fileutils'
require 'shellwords'
require 'tmpdir'

# mruby-compiler builds from a copy of Prism's sources kept in the repository,
# not from a submodule, so that every archive of the tree builds: the ones
# GitHub makes from a tag leave a submodule out. A Prism upgrade comes to
#
#   rake prism:vendor TAG=v2.1.0 [PRISM=<a checkout or URL of ruby/prism>]
#
# which replaces the copy with the files of that tag the build reads and
# records the tag and its commit in REVISION, then a build and the tests.
# Only what is copied here is in the repository: Prism's own tests, bindings
# and the templates for them are not.
PRISM_VENDOR_DIR = "#{MRUBY_ROOT}/mrbgems/mruby-compiler/vendor/prism"
PRISM_VENDOR_PATHS = %w[
  LICENSE.md
  config.yml
  include
  src
  templates/template.rb
  templates/ext
  templates/include
  templates/src
]

namespace :prism do
  desc "replace the vendored Prism with release TAG (PRISM=checkout or URL)"
  task :vendor do
    tag = ENV['TAG'] or abort "prism:vendor: name the Prism release with TAG=vX.Y.Z"
    repo = ENV['PRISM'] || 'https://github.com/ruby/prism.git'
    Dir.mktmpdir do |tmp|
      src = repo
      unless File.directory?(repo)
        src = "#{tmp}/prism.git"
        sh "git clone --quiet --bare --depth 1 --branch #{tag.shellescape} #{repo.shellescape} #{src.shellescape}"
      end
      commit = IO.popen(%W(git -C #{src} rev-parse --verify #{tag}^{commit}), &:read).strip
      abort "prism:vendor: no #{tag} in #{repo}" unless $?.success?

      FileUtils.rm_rf(PRISM_VENDOR_DIR)
      FileUtils.mkdir_p(PRISM_VENDOR_DIR)
      sh "git -C #{src.shellescape} archive --format=tar #{commit} #{PRISM_VENDOR_PATHS.shelljoin}" \
         " | tar -C #{PRISM_VENDOR_DIR.shellescape} -xf -"
      File.write("#{PRISM_VENDOR_DIR}/REVISION", "#{tag} #{commit}\n")
      puts "vendored Prism #{tag} (#{commit}) into #{PRISM_VENDOR_DIR}"
    end
  end
end
