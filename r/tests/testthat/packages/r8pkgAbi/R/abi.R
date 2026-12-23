# abi.R
# ::r8pkgAbi::
# 2026- EDG rtemis.org

# The exports table of r8pkgR, changed so that registration refuses it
# (`src/abi.c` lists the changes), as an external pointer; 0 changes nothing.
table <- function(kind) .Call(abi_table, as.integer(kind))

# The status that R8Api.protect returns for a callback that raises an R error.
protect_status <- function() .Call(abi_protect_status)

# The status and the code of each call of R8's API that the impl function of
# table 18 makes while R8 holds a jump (R8Api.protect, then
# R8Api.with_fields), and the runs of the protection's callback.
held_calls <- function() .Call(abi_held_calls)

# The code that R8Api.value_state, or upcast_state with `upcast`, reports for
# this package's read of `x` as a value of `type`; "" when it lends the state.
lend <- function(x, type, upcast = FALSE) .Call(abi_lend, x, type, upcast)[[1L]]

# The message of the refusal that `lend()` reports; "" when it lends the state.
lend_message <- function(x, type, upcast = FALSE) {
  .Call(abi_lend, x, type, upcast)[[2L]]
}

# The code that R8Api.new_value reports for a state of this package wrapped
# as a value of `type`.
wrap <- function(type) .Call(abi_wrap, type)

# The code and the message that R8Api.new_value reports for a state wrapped
# as a value of `type` under the module of r8pkgR.
wrap_in_r8pkgR <- function(type) .Call(abi_wrap_in_r8pkgR, type)

# The value that R8Api.value_of_fields builds from the list `fields`, or the
# code that it reports.
of_fields <- function(type, fields, hash, variant = NULL) {
  .Call(abi_of_fields, type, variant, hash, fields)
}

# The value that R8Api.with_fields builds from `x` and the named list `fields`,
# or the code and the message that it reports.
with_fields <- function(x, fields) .Call(abi_with_fields, x, fields)

# The code that R8Api.pin reports for the bytes `record` from this package.
pin <- function(record) .Call(abi_pin, record)

# `x` after the first string of `value` is written into it in place.
set_first <- function(x, value) .Call(abi_set_first, x, value)

# The code and the message of each refusal of R8Api.protect and
# R8Api.view_doubles for a null pointer or a length above R's, in pairs.
refusals <- function() .Call(abi_refusals)

# The code and the message of the error of r8pkgR's impl function
# `magnitude`, which declares one argument, called with none.
call_without_arguments <- function() .Call(abi_call_without_arguments)
