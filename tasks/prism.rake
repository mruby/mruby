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

# Writes the PRISM_VENDOR_PATHS of release `tag` of `repo` (a checkout or a
# URL) into `dest` and answers the commit the tag names.
def prism_export(tag, repo, dest, tmp)
  src = repo
  unless File.directory?(repo)
    src = "#{tmp}/prism.git"
    sh "git clone --quiet --bare --depth 1 --branch #{tag.shellescape} #{repo.shellescape} #{src.shellescape}"
  end
  commit = IO.popen(%W(git -C #{src} rev-parse --verify #{tag}^{commit}), &:read).strip
  abort "prism: no #{tag} in #{repo}" unless $?.success?
  FileUtils.mkdir_p(dest)
  sh "git -C #{src.shellescape} archive --format=tar #{commit} #{PRISM_VENDOR_PATHS.shelljoin}" \
     " | tar -C #{dest.shellescape} -xf -"
  commit
end

namespace :prism do
  desc "replace the vendored Prism with release TAG (PRISM=checkout or URL)"
  task :vendor do
    tag = ENV['TAG'] or abort "prism:vendor: name the Prism release with TAG=vX.Y.Z"
    repo = ENV['PRISM'] || 'https://github.com/ruby/prism.git'
    Dir.mktmpdir do |tmp|
      FileUtils.rm_rf(PRISM_VENDOR_DIR)
      commit = prism_export(tag, repo, PRISM_VENDOR_DIR, tmp)
      File.write("#{PRISM_VENDOR_DIR}/REVISION", "#{tag} #{commit}\n")
      puts "vendored Prism #{tag} (#{commit}) into #{PRISM_VENDOR_DIR}"
    end
  end

  # The vendored files are edited only by prism:vendor; a change made by hand
  # would be lost at the next upgrade, and belongs in ruby/prism instead.
  desc "check the vendored Prism is the release REVISION names (PRISM=checkout or URL)"
  task :verify do
    rev = "#{PRISM_VENDOR_DIR}/REVISION"
    tag, recorded = File.read(rev).split if File.exist?(rev)
    abort "prism:verify: #{rev} names no tag and commit" unless tag && recorded
    repo = ENV['PRISM'] || 'https://github.com/ruby/prism.git'
    Dir.mktmpdir do |tmp|
      fresh = "#{tmp}/prism"
      commit = prism_export(tag, repo, fresh, tmp)
      if commit != recorded
        abort "prism:verify: #{tag} is #{commit} in #{repo}, REVISION says #{recorded}"
      end
      File.write("#{fresh}/REVISION", File.read(rev))
      diff = IO.popen({"LC_ALL" => "C"}, %W(diff -r -q #{fresh} #{PRISM_VENDOR_DIR}), &:read)
      unless $?.success?
        abort "prism:verify: the vendored Prism differs from #{tag}; " \
              "run `rake prism:vendor TAG=#{tag}` to restore it\n" +
              diff.gsub(fresh, tag).gsub("#{MRUBY_ROOT}/", "")
      end
      puts "prism:verify: the vendored Prism is #{tag} (#{commit})"
    end
  end
end
