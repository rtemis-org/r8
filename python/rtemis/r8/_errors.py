"""The exceptions of the package."""


class Error(Exception):
    """An error of R8, with its stable code in `code`."""

    code: str


class DeclarationError(Error, TypeError):
    """A declaration that R8 refuses, such as a type of a pattern that does not
    compile."""


# A traceback names each class by the module that exports it.
Error.__module__ = DeclarationError.__module__ = "rtemis.r8"
