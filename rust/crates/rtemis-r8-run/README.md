# rtemis-r8-run

Command line programs and functions of tables as steps of an R8 workflow.

- `find()` gives the file of a program that a terminal finds by its name, through the folders of `PATH`, or the reason that there is none, with the nearest name.
- `Environment::new()` chooses the variables that a program gets: `PATH`, the home and the temporary folder, the settings of the language, the library paths of the system, R, Python, and Perl, and those that the call names. It lists the others.
- `run()` starts the programs of one step, each joined to the next by a pipe of the system, waits for all of them, and gives the end of each, with its CPU time and its most memory. A failure or the interrupt of the host ends the programs that still run, with what they started, and so does a signal that asks R8 itself to end. A process that a program leaves running has 30 seconds to end by itself; then it is stopped, and the step fails. No system shell reads the arguments, and no byte between two programs passes through R8. What each program prints as its errors goes to a file, and so does the output of the last one.
- A `Stop` ends the programs of `run()` from another thread, and a `SignalHold` keeps a signal that asks R8 to end until the caller has written its records.
- `Outcome::failed()` names the program that made a step fail, and `Outcome::is_cut_short()` tells a program that ended because the next one had read enough.
- `RunFolder::create()` makes the folder of a run, and `RunFolder::step()` one in it for each attempt at a step, with the folder `work/` of its programs. Each is made once, so that a later run or attempt changes no file of an earlier one.
- `prepare()` gives the plan of a run and starts nothing: it finds and hashes the programs that the steps can start, checks the files that the arguments name, and finds the steps whose results an earlier run holds, by the key of each step.
- `tables::compute()` and `tables::read_cells()` give the table of one of r8's functions of tables, such as `filter()`, from arguments that a host gives by the trait `TableArguments`. A step that calls such a function is computed by the same code, once a step that runs reads its table, or at the end of the run where no step reads it.
- `StepFolder::link_inputs()` links the inputs of a step in `inputs/`, beside `work/`, each by the name that the user gave it, and gives the paths by which a program reads them, such as `../inputs/1/reads.fq`. `LinkedInputs::changed()` names an input that changed while the step ran.

Programs run on macOS and Linux. On Windows, `run()` refuses every step.

## License

BSD-3-Clause.
