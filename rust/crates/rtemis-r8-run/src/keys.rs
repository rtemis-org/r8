//! The key of a step that calls one of r8's functions of tables, which its table has as its
//! origin.

use std::borrow::Cow;
use std::path::{Path, PathBuf};

use rtemis_r8::identity::Digest;
use rtemis_r8::identity::step::{FunctionArgument, FunctionParts, function_key};
use rtemis_r8::ir::{Argument, Constant, Literal, StepCall};
use rtemis_r8::math::{MathLibrary, library};
use rtemis_r8::registry::changes_result;
use rtemis_r8::value::Cell;
use rtemis_r8_io::descriptor::path_beside;
use rtemis_r8_io::read_file;

use crate::calls::{literal, with_given};
use crate::prepare::{Preparing, StepFault};
use crate::values::{Given, InputValue};

/// The build of r8 by which the keys of its functions' steps are made, for
/// [`crate::WorkflowCall::build`], which the variable `R8_BUILD_ID` states when r8 is built:
/// the version of a release, or the commit of a build from a tree without changes. `None` where
/// it is unset or empty, as in a development build, whose code nothing states: its steps have
/// no key and always run.
pub fn build_id() -> Option<&'static str> {
    option_env!("R8_BUILD_ID").filter(|id| !id.is_empty())
}

/// The settings of r8 that can change the table of a function, by name. The functions of the
/// platform's library can differ in the last bit between systems, which the entry `system`
/// tells apart.
pub(crate) fn settings() -> Vec<(String, String)> {
    let library = library();
    let mut out = vec![("math_library".to_string(), library.name().to_string())];
    if library == MathLibrary::Platform {
        let system = format!("{} {}", std::env::consts::OS, std::env::consts::ARCH);
        out.push(("system".into(), system));
    }
    out
}

/// What an argument of the key holds, before the key borrows it.
enum Part<'c> {
    Constant(Cow<'c, Constant>),
    Value(Literal),
    File(String, Digest, Option<Digest>),
    Made(Digest),
}

impl Preparing<'_, '_> {
    /// `call -> key`: the key of a step that calls the function of `call`, where every value
    /// that it reads has an identity; `None` where one is sensitive, is not known yet, or is a
    /// table without a key, and in a build that states no identity.
    pub fn function_key(&mut self, call: &StepCall) -> Result<Option<Digest>, StepFault> {
        let Some(build) = self.call.build else {
            return Ok(None);
        };
        let mut parts = Vec::with_capacity(call.args.len());
        for (name, argument) in &call.args {
            if !changes_result(name) {
                continue;
            }
            let part = match argument {
                Argument::Constant(c) => {
                    let mut held = c.sources().into_iter().map(|p| self.values.read(p));
                    if held.any(|x| x.sensitive || matches!(x.given, Given::Later)) {
                        return Ok(None);
                    }
                    // The key is that of the call with the values written.
                    let c = with_given(c, &self.values).map_err(StepFault::NoConstant)?;
                    Part::Constant(c)
                }
                Argument::Source(path) => {
                    let held = self.values.read(path);
                    if let Some(origin) = held.origin {
                        parts.push((&**name, Part::Made(origin)));
                        continue;
                    }
                    if held.sensitive {
                        return Ok(None);
                    }
                    match held.given {
                        // It counts as left out.
                        Given::Absent => continue,
                        Given::One(Cell::File(file)) => {
                            let descriptor = match self.descriptor(call) {
                                Some(path) => Some(self.digest_of(&path)?),
                                None => None,
                            };
                            let contents = file.contents();
                            let name = contents.basename.to_string();
                            Part::File(name, contents.digest, descriptor)
                        }
                        Given::One(cell)
                            if !matches!(cell, Cell::Table(_))
                                && InputValue::of(&cell).is_empty() =>
                        {
                            Part::Value(literal(&cell))
                        }
                        Given::One(_) | Given::Several(_) | Given::Later => return Ok(None),
                    }
                }
                Argument::Function(_) | Argument::Named(_) => return Ok(None),
            };
            parts.push((&**name, part));
        }
        let arguments: Vec<_> = (parts.iter())
            .map(|(name, part)| {
                let argument = match part {
                    Part::Constant(c) => FunctionArgument::Constant(c),
                    Part::Value(l) => FunctionArgument::Value(l),
                    Part::File(name, digest, descriptor) => FunctionArgument::File {
                        name,
                        digest: *digest,
                        descriptor: *descriptor,
                    },
                    Part::Made(key) => FunctionArgument::Made(*key),
                };
                (*name, argument)
            })
            .collect();
        Ok(Some(function_key(&FunctionParts {
            build,
            function: call.callee.qualified_name(),
            settings: &self.settings,
            arguments: &arguments,
        })))
    }

    /// The file that describes the one that `call` reads: the one beside it, unless the call
    /// leaves it out.
    pub fn descriptor(&self, call: &StepCall) -> Option<PathBuf> {
        let argument = |name: &str| {
            let found = call.args.iter().find(|(n, _)| **n == *name);
            found.map(|(_, a)| a)
        };
        let is_left_out = match argument("descriptor") {
            Some(Argument::Constant(Constant::Value { value, .. })) => {
                *value == Literal::Logical(false)
            }
            Some(Argument::Source(path)) => {
                matches!(
                    self.values.read(path).given,
                    Given::One(Cell::Logical(false))
                )
            }
            _ => false,
        };
        let Some(Argument::Source(path)) = argument("file").filter(|_| !is_left_out) else {
            return None;
        };
        let Given::One(Cell::File(file)) = self.values.read(path).given else {
            return None;
        };
        let beside = PathBuf::from(path_beside(file.path()?));
        beside.is_file().then_some(beside)
    }

    fn digest_of(&mut self, path: &Path) -> Result<Digest, StepFault> {
        let path = path.to_string_lossy();
        let read = read_file(&path, self.call.directory, &[], self.hashes, self.report);
        Ok(read?.0.contents().digest)
    }
}

#[cfg(test)]
mod tests;
