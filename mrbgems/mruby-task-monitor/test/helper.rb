# Shared by the test files of this gem, which mrbgem.rake loads this one before.
# The same helper as mruby-task-thread's, so the two coincide when both
# suites load into one mrbtest VM.

# The shape of a program that runs as a task (an embedded runner's main
# script): the block is the main program, and Task.run drives it. An
# exception the block raises (a skip, an assertion that raises) ends the
# task as its result, so it is raised again here for mrbtest to see.
def run_in_task
  error = nil
  Task.new do
    begin
      yield
    rescue Exception => e
      error = e
    end
  end
  Task.run
  raise error if error
end
