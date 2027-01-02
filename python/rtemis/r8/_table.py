"""The class statement of a table, `class Visits(r8.Table, namespace="demo")`.

The metaclass reads the statement as that of a struct reads its own (`_struct.py`): the
header from the class's keywords, and each column from its annotation and the call after
`=`. The core checks the declaration and declares it.
"""

import datetime
import functools
import inspect
from collections.abc import Buffer, Callable, Mapping, Sequence
from string.templatelib import Template
from typing import Any, Literal, Self, cast, dataclass_transform

from rtemis.r8 import _core, _struct, _types, _viewer
from rtemis.r8._core import Expr, Rule

type How = Literal["left", "inner", "right", "full", "semi", "anti"]
type Relationship = Literal["many_to_one", "one_to_one", "one_to_many", "many_to_many"]
type MustMatch = Literal["none", "x", "y", "both"]


def refusing[F: Callable[..., Any]](function: F) -> F:
    """`function`, whose refusal of an argument of a name that it does not take is the
    core's, with the parameter to use. A call that `function` takes pays for one call
    more, and an error of its body passes as it is. `rename()`, whose parameters take their
    arguments by position alone, keeps the refusal of Python."""

    @functools.wraps(function)
    def call(*args: Any, **named: Any) -> Any:
        try:
            return function(*args, **named)
        except TypeError:
            taken = inspect.signature(function).parameters.values()
            by_name = [p.name for p in taken if p.kind is p.KEYWORD_ONLY]
            others = [p.name for p in taken if p.kind is p.POSITIONAL_OR_KEYWORD]
            others = [name for name in others if name != "self"]
            if named.keys() <= {*by_name, *others}:
                raise
        name = getattr(function, "__name__", "")
        _core.refuse_arguments(name, others, by_name, list(named.items()))

    return cast(F, call)


@dataclass_transform(
    kw_only_default=True,
    frozen_default=True,
    eq_default=False,
    field_specifiers=(_types.column,),
)
class TableMeta(_struct.DeclaredMeta):
    """The class of each table type, which declares it."""

    __r8_declaration__: _core.TableDeclaration

    # Type checkers refuse `Self` in a metaclass.
    def __new__(  # noqa: PYI034
        meta,
        name: str,
        bases: tuple[type, ...],
        body: dict[str, Any],
        /,
        *,
        namespace: str | None = None,
        description: str = "",
        rules: Rule | Sequence[Rule] = (),
        version: int = 1,
        open: bool = False,
    ) -> TableMeta:
        body = dict(body)
        body.setdefault("__slots__", ())
        if _core.TableValue in bases:
            return super().__new__(meta, name, bases, body)
        for base in bases:
            if isinstance(base, TableMeta) and base is not Table:
                _core.refuse_subclass(name, base.__name__, True)
        header = {
            "description": description,
            "rules": rules,
            "version": version,
            "open": open,
        }
        if namespace is not None:
            header["namespace"] = namespace
        columns = _struct.members_of(body, _core.Column)
        declaration = _core.declare_table(
            name, header, columns, *_struct.package_of(body["__module__"])
        )
        body |= keys_of(declaration)
        body["__r8_declaration__"] = declaration
        made = super().__new__(meta, name, bases, body)
        _core.hold_class(made)
        return made

    @property
    def __signature__(cls) -> inspect.Signature:
        """The columns as keyword arguments, which `help()` and an editor show. A column
        that a table can lack has the default `...`."""
        own = cls.__dict__.get("__r8_declaration__")
        types = inspect.get_annotations(cls)
        empty = inspect.Parameter.empty
        parts = [
            inspect.Parameter(
                name,
                inspect.Parameter.KEYWORD_ONLY,
                default=empty if required else ...,
                annotation=types.get(name, empty),
            )
            for name, required in ([] if own is None else own.required)
            if name.isidentifier()
        ]
        return inspect.Signature(parts)

    # A class statement that runs again makes another class of the same declaration.
    def __instancecheck__(cls, instance: Any) -> bool:
        return cls.__subclasscheck__(type(instance))

    def __subclasscheck__(cls, subclass: type) -> bool:
        if super().__subclasscheck__(subclass):
            return True
        own = cls.__dict__.get("__r8_declaration__")
        return own is not None and own == getattr(subclass, "__r8_declaration__", None)


class Table(_core.TableValue, metaclass=TableMeta):
    """The base of a declared table type.

    A class of it declares a table type, each column an annotation and the call of
    `r8.column()` with the type of its cells::

        class Visits(r8.Table, namespace="demo", rules=r8.rule(col.end >= col.start)):
            patient: r8.Vec[str] = r8.column(r8.type_character(), unique=True)
            start: r8.Vec[float] = r8.column(r8.type_double(), unit="days")
            end: r8.Vec[float] = r8.column(r8.type_double(), unit="days")

    The keywords of the class are its `namespace`, its `description`, its `rules`, which
    each row satisfies, its `version`, and `open`, whether a table can have other
    columns. The namespace is by default the package of the module, and a script or a
    notebook states it.

    A call of the class makes a table of sequences or arrays of one length. It is checked
    whole and never changes, and a name in brackets reads a column::

        visits = Visits(patient=["a", "b"], start=[0.0, 1.5], end=[2.0, 4.0])
        visits["start"][0]

    A column of the type `r8.type_factor()` is annotated by `r8.Categorical`, or by
    `r8.Ordinal` where its levels have an order, and reads as that object.

    `==` of two tables is one `bool`: whether both are of one type and hold equal cells.
    Two missing cells are equal, and so are two `nan`; `nan` and a missing cell differ.

    `visits[Visits.start]` reads the column as well, and a type checker then knows the
    type of its items. A column whose name is an attribute of every table, such as
    `rows` or `filter`, is declared under another attribute, with its name in the call::

        n_rows: r8.Vec[int] = r8.column(r8.type_integer(), name="rows")

    A method such as `filter()` makes a table of another and leaves its own as it is.
    An expression, such as the condition of `filter()`, names the columns by `col`,
    `col.age > 65`, or is a text of r8 in a template string, `t"age > 65"`.

    A call that gives a table outside the declaration raises `ValidationError`, which
    names each problem.
    """

    # A table has columns and rows, and is no sequence of either.
    __iter__ = None

    @refusing
    def filter(
        self,
        rule: Template | Expr,
        *,
        n_threads: int | None = None,
        verbosity: int = 1,
    ) -> Self:
        """The rows where the condition `rule` is true::

            visits.filter((col.end - col.start > 2) & (col.patient != "b"))
            visits.filter(t'end - start > 2 && patient != "b"')

        `col` of `rtemis.r8` names the columns, and each comparison beside `&` or `|` stands
        in parentheses. Python's variables and values enter as constants.
        A template string holds r8's text and takes a value of the program,
        ``t"end - start > {limit}"``: one constant, a list of constants, or an `r8.rule()`.
        A brace of r8's `if` is then doubled,
        ``t"if start > {limit} {{ end > 2 }} else {{ true }}"``. A plain string raises
        `TypeError`.

        A condition that is missing in a row is refused:
        ``r8.fill_missing(col.age > 65, False)`` leaves the rows without an age out, and
        with `True` it keeps them. A column whose name is no word stands in brackets,
        ``col["mean sbp"] > 140``. A name that no column has raises `ColumnNotFoundError`.
        A condition that reads no column, such as the ``t"true"`` by which a program filters nothing, keeps every row or none, and an
        information message says so.

        `n_threads` is the number of threads that the work may use, by default a number
        that r8 chooses. The messages of the call go to the logger `rtemis.r8`, and are
        printed where the application has configured no handler; with `verbosity=0` there
        are none.
        """
        return _core.table_verb(
            self, "filter", rule=rule, n_threads=n_threads, verbosity=verbosity
        )

    @refusing
    def set(
        self,
        values: Mapping[str, Template | Expr | Sequence[Any] | Buffer] | None = None,
        *,
        by: str | Sequence[str] | None = None,
        types: Mapping[str, Any] | None = None,
        unit: Mapping[str, str | None] | None = None,
        description: Mapping[str, str | None] | None = None,
        of: Mapping[str, str | None] | None = None,
        sensitive: Mapping[str, bool] | None = None,
        unique: Mapping[str, bool] | None = None,
        reorder_levels: bool = False,
        convert_zones: bool = False,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The table with columns added or replaced, each by its name: an expression of
        `col` or a template string is a calculation over the rows, and a sequence or an
        array holds the cells::

            visits.set({"days": col.end - col.start, "site": ["north", "south"]})
            visits.set({"days": t"end - start"})

        Each calculation reads the columns of the table that the method is called on. An
        aggregate in it, such as `r8.mean(col.end)`, is over all rows, or over the rows of each
        group by the columns `by`. The texts of a column are a list, one for each row, and
        one text for every row is a value in a template string, `t"{site}"`. A plain string
        raises `TypeError`. A categorical column stores a computed text as the
        level that it names, and one whose type takes any levels refuses it. A column that
        the class declares keeps its type, and its values are checked; a table takes another
        column where its class is `open`.

        Of a column that the class does not declare, a dictionary by column states the type
        and the facts::

            x.set(types={"dose": r8.type_double()}, unit={"dose": "mg"})

        `types` gives the type of a column of `values`, or converts a column of the table,
        which keeps its facts; `reorder_levels` then puts the levels of a factor in the
        order of the type, and `convert_zones` gives date-times its zone at the same
        instants, each refused otherwise. `unit` is the unit as it is written for a
        reader, such as "mg/L" or "mmHg", `description` a text, and `of` the column whose
        original texts the column holds; `None` removes each. `True` in `sensitive` marks a
        column, so that no print and no message shows its values, and in `unique` one whose
        values are all distinct, which every later table of it then checks; `False` removes
        the mark. A column that the class
        declares has its type and its facts from the class, and a call that states them is
        refused.

        `n_threads` is the number of threads that the work may use, `memory_limit` the
        bytes that the call may take, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "set",
            values=values,
            by=by,
            types=types,
            unit=unit,
            description=description,
            of=of,
            sensitive=sensitive,
            unique=unique,
            reorder_levels=reorder_levels,
            convert_zones=convert_zones,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def summarize(
        self,
        aggregates: Mapping[str, Template | Expr],
        *,
        by: str | Sequence[str] | None = None,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """One row for each group by the columns `by`, or one row in all, with the value
        of each calculation of `aggregates` by the name of its column::

            visits.summarize({"visits": r8.n(), "longest": r8.max(col.end - col.start)})

        The columns of `by` come first, and the groups stand in the order in which each
        first appears. `n_threads` is the number of threads that the work may use,
        `memory_limit` the bytes that the call may take, and `verbosity=0` silences the
        messages.
        """
        return _core.table_verb(
            self,
            "summarize",
            aggregates=aggregates,
            by=by,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def map(
        self,
        f: Template | Callable[..., Any],
        *,
        return_type: Any = None,
        n_threads: int | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The table of the values that `f`, a text of r8 in a template string or a function
        of Python, gives for each column, under the names of the columns::

            labs.select(["age", "crp"]).map(t"mean")
            labs.select(["age", "crp"]).map(t"range(.x, skip_missing = true)")
            labs.select("crp").map(t"(.x - {center}) / {scale}")

        `.x` stands for the whole column, `|col| col - mean(col)` gives it another name, and
        the name of a function, `t"mean"`, stands for its call. One value for a column gives
        one row, two give two rows, and a value for each row gives the rows of the table.
        Every column is mapped, and `select()` chooses columns. The new table has no declared
        class, and a column computed from a sensitive one stays sensitive.

        A function of Python is called once for each column, with its `Vec`, and
        `return_type` states what it returns: the type of one value, or `r8.type_vec()` of
        that type for several, as many for each column::

            labs.select(["age", "bmi"]).map(spread, return_type=r8.type_double())
            labs.select(["age", "bmi"]).map(ranks, return_type=r8.type_vec(r8.type_integer()))

        A value of another type is refused, and so is a missing one. The cells of a factor are
        one value of its type, `r8.type_factor()`. A table with a sensitive column is refused
        before the first call. An exception of the function passes with a note of the column. A
        text of r8 takes no `return_type`.

        `n_threads` is the number of threads that the work may use, and `verbosity=0`
        silences the messages.
        """
        return _core.table_verb(
            self,
            "map",
            f=f,
            return_type=return_type,
            n_threads=n_threads,
            verbosity=verbosity,
        )

    @refusing
    def pivot(
        self,
        names_from: str,
        *,
        values_from: str | Sequence[str] | None = None,
        aggregates: Mapping[str, Template | Expr] | None = None,
        by: str | Sequence[str] | None = None,
        fill: object = None,
        separator: str = "_",
        max_columns: int | None = None,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The wide form: a column for each value of the column `names_from`, and a row
        for each group by the columns `by`. The cells are those of `values_from`, or the
        value of each calculation of `aggregates` over the rows of the cell::

            labs.pivot("test", values_from="value", by="patient")
            labs.pivot("test", aggregates={"n": r8.n()}, by="patient")

        Without `by`, the groups are those of every column that the call does not name, which
        a message lists. `fill` is the value of a cell that no row gives, by default a
        missing one, or the calculation over no rows. `separator` stands between the
        parts of a new name where there are several value columns or calculations.

        A call that makes more than `max_columns` columns is refused. `n_threads` is the
        number of threads that the work may use, `memory_limit` the bytes that the call
        may take, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "pivot",
            names_from=names_from,
            values_from=values_from,
            aggregates=aggregates,
            by=by,
            fill=fill,
            separator=separator,
            max_columns=max_columns,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def unpivot(
        self,
        columns: str | Sequence[str] | Mapping[str, str | Sequence[str]],
        *,
        names_to: str = "name",
        values_to: str | None = None,
        labels: str | Sequence[str] | None = None,
        drop_missing: bool = False,
        row_order: Literal["row_major", "column_major"] = "row_major",
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The long form: the columns `columns` stacked into one column, `values_to` or
        `value`, beside the column `names_to` of their names. The other columns are
        repeated::

            visits.unpivot(["sbp_1", "sbp_2"], names_to="visit", values_to="sbp")

        A dictionary makes several value columns, each of the columns that it lists, and
        `labels` names the places in the lists::

            visits.unpivot(
                {"sbp": ["sbp_1", "sbp_2"], "dbp": ["dbp_1", "dbp_2"]},
                names_to="visit",
                labels=["first", "second"],
            )

        `drop_missing` leaves out the rows whose values are all missing. The rows of one
        row of the table stand together, or, with `row_order="column_major"`, those of
        one stacked column. `n_threads` is the number of threads that the work may use,
        `memory_limit` the bytes that the call may take, and `verbosity=0` silences the
        messages.
        """
        return _core.table_verb(
            self,
            "unpivot",
            columns=columns,
            names_to=names_to,
            values_to=values_to,
            labels=labels,
            drop_missing=drop_missing,
            row_order=row_order,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def join(
        self,
        y: Table,
        *,
        by: str | Sequence[str] | None = None,
        by_y: str | Sequence[str] | None = None,
        how: How = "left",
        relationship: Relationship = "many_to_one",
        must_match: MustMatch = "none",
        suffix_y: str | None = None,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The rows of the table, each with the row of `y` whose keys are equal::

            visits.join(patients, by="patient")

        `by` names the key columns, by default the names that the two tables share, which
        a message states, and `by_y` those of `y` where their names differ. A missing key
        equals a missing key.

        `how` says which rows the result has: `"left"` every row of the table, `"inner"`
        those that match, `"right"` every row of `y`, and `"full"` every row of both;
        `"semi"` gives the rows of the table that match, and `"anti"` those that do not,
        without columns of `y`. `relationship` states how many rows may match, by default
        many rows of the table to one of `y`, and `must_match` the tables, `"x"`, `"y"`,
        or `"both"`, whose every row must match, where `"x"` is the table of the method.
        A call that breaks either is refused.

        A column of `y` whose name the table has takes the suffix `suffix_y`, without
        which the call is refused. `n_threads` is the number of threads that the work may
        use, `memory_limit` the bytes that the call may take, and `verbosity=0` silences
        the messages.
        """
        return _core.table_verb(
            self,
            "join",
            y=y,
            by=by,
            by_y=by_y,
            how=how,
            relationship=relationship,
            must_match=must_match,
            suffix_y=suffix_y,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def join_asof(
        self,
        y: Table,
        asof: str,
        *,
        by: str | Sequence[str] | None = None,
        by_y: str | Sequence[str] | None = None,
        asof_y: str | None = None,
        search_direction: Literal["backward", "forward"] = "backward",
        allow_exact_matches: bool = True,
        max_distance: float | datetime.timedelta | None = None,
        how: How = "left",
        relationship: Relationship = "many_to_one",
        must_match: MustMatch = "none",
        suffix_y: str | None = None,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The rows of the table, each with the row of `y` of equal keys whose value of
        an ordered column is the nearest at or before its own::

            visits.join_asof(
                labs, "visit_date", asof_y="lab_date", by="patient",
                max_distance=datetime.timedelta(days=30),
            )

        `asof` is the ordered column, of numbers, dates, or date-times, and `asof_y` that
        of `y` where its name differs. `search_direction="forward"` takes the nearest at
        or after, and `allow_exact_matches=False` leaves out an equal value.
        `max_distance` bounds the distance: a number for numbers, and a `timedelta` for
        dates and date-times. The other arguments are those of `join()`.
        """
        return _core.table_verb(
            self,
            "join_asof",
            y=y,
            asof=asof,
            by=by,
            by_y=by_y,
            asof_y=asof_y,
            search_direction=search_direction,
            allow_exact_matches=allow_exact_matches,
            max_distance=max_distance,
            how=how,
            relationship=relationship,
            must_match=must_match,
            suffix_y=suffix_y,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def join_overlap(
        self,
        y: Table,
        bounds: Literal["[]", "[)", "(]", "()"],
        *,
        by: str | Sequence[str] | None = None,
        by_y: str | Sequence[str] | None = None,
        point: str | None = None,
        point_y: str | None = None,
        endpoints: Sequence[str] | None = None,
        endpoints_y: Sequence[str] | None = None,
        how: How = "left",
        relationship: Relationship = "many_to_one",
        must_match: MustMatch = "none",
        suffix_y: str | None = None,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The rows of the table, each with the row of `y` of equal keys, where a point of
        one table is within an interval of the other::

            labs.join_overlap(
                stays, "[)", point="day", endpoints_y=["admitted", "left"], by="patient"
            )

        `bounds` says whether the start and the end are in the interval: `"[)"` has the
        start and not the end. The call names `point`, a column of the table, and
        `endpoints_y`, the start and the end in `y`, or `endpoints` of the table and
        `point_y` of `y`. The other arguments are those of `join()`.
        """
        return _core.table_verb(
            self,
            "join_overlap",
            y=y,
            bounds=bounds,
            by=by,
            by_y=by_y,
            point=point,
            point_y=point_y,
            endpoints=endpoints,
            endpoints_y=endpoints_y,
            how=how,
            relationship=relationship,
            must_match=must_match,
            suffix_y=suffix_y,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def select(self, columns: str | Sequence[str], *, verbosity: int = 1) -> Table:
        """The columns named, those that the class declares first::

            visits.select(["patient", "start"])

        Without a column that the class requires, the result is of the type `R8::Raven`,
        which takes any columns. A rule that reads a column left out does not hold for
        it, which a message says; with `verbosity=0` there is none.
        """
        return _core.table_verb(self, "select", columns=columns, verbosity=verbosity)

    @refusing
    def drop(self, columns: str | Sequence[str], *, verbosity: int = 1) -> Table:
        """The table without the columns named::

            visits.drop("end")

        Its type and its messages are those of `select()`.
        """
        return _core.table_verb(self, "drop", columns=columns, verbosity=verbosity)

    @refusing
    def sort(
        self,
        by: str | Sequence[str],
        *,
        descending: str | Sequence[str] | None = None,
        n_threads: int | None = None,
        verbosity: int = 1,
    ) -> Self:
        """The rows in the order of the columns `by`; the first decides, and each next
        one orders the rows that tie::

            visits.sort(["start", "patient"], descending="start")

        `descending` names the columns of `by` that descend. Rows that tie in every
        column keep their order, and missing values come last. `n_threads` is the number
        of threads that the work may use, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "sort",
            by=by,
            descending=descending,
            n_threads=n_threads,
            verbosity=verbosity,
        )

    @refusing
    def view(self) -> None:
        """Opens the table in a tab beside the notebook, with a field for a filter,
        and a click on a header sorts it::

            visits.view()

        The cell shows the table as a print does, which the notebook keeps. The tab reads
        the rows in sight alone, holds the table as it is at the call, and withholds the
        cells of a sensitive column. The filter is a condition as
        `filter()` takes it, such as `age > 60`. "New Cell" adds the filter and the sort to
        the notebook. The tab opens
        in JupyterLab and Notebook, and in VS Code with the extension of r8. Outside a
        notebook the call raises `RuntimeError`.
        """
        _viewer.view(self)

    @refusing
    def deduplicate(
        self,
        *,
        by: str | Sequence[str] | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Self:
        """The first row of each combination of values of the columns `by`, by default of
        every column::

            visits.deduplicate(by="patient")

        The rows keep their order and every column, so that `sort()` before the call
        decides which row is the first. A missing value equals a missing
        value, and `nan` equals `nan`. `memory_limit` is the number of bytes that the call
        may take, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "deduplicate",
            by=by,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    @refusing
    def pairwise_cor(
        self,
        columns: str | Sequence[str],
        *,
        coefficient: Literal["pearson", "spearman"] = "pearson",
        skip_missing: bool = False,
        n_threads: int | None = None,
        memory_limit: float | None = None,
        verbosity: int = 1,
    ) -> Table:
        """The correlation of each pair of `columns`, which hold numbers, one row for each
        pair::

            labs.pairwise_cor(["age", "crp", "wbc"], coefficient="spearman")

        The result is of the type `R8::Raven`, with the names `column_x` and `column_y`,
        the `correlation`, from -1 to 1, and `n_used`, the number of rows that it reads.
        `coefficient` is `"pearson"`, the linear correlation of the numbers, or
        `"spearman"`, that of their ranks, where equal numbers have the mean of their
        ranks.

        A missing value in a pair makes its correlation missing; `skip_missing=True` leaves
        out the rows where one of the two columns has one. The correlation of fewer than two
        rows, of a column whose numbers are all equal, or of a column that holds `nan`, is
        `nan`. Where a column is sensitive, so are
        `correlation` and `n_used`.

        `n_threads` is the number of threads that the work may use, `memory_limit` the
        bytes that the call may take, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "pairwise_cor",
            columns=columns,
            coefficient=coefficient,
            skip_missing=skip_missing,
            n_threads=n_threads,
            memory_limit=memory_limit,
            verbosity=verbosity,
        )

    def rename(
        self,
        from_: str | Sequence[str],
        to: str | Sequence[str] = (),
        /,
        *,
        verbosity: int = 1,
    ) -> Self:
        """The table whose column `from_` has the name `to`; two lists rename several
        columns, pair by pair::

            visits.rename("comment", "note")

        A column that the class requires keeps its name. A column that takes a declared
        name takes the declared type, and its values are checked. `verbosity=0` silences
        the messages.
        """
        names: dict[str, Any] = {"from": from_, "to": to}
        return _core.table_verb(self, "rename", **names, verbosity=verbosity)

    def set_levels(
        self,
        column: str,
        levels: str | Sequence[str] | None = None,
        *,
        verbosity: int = 1,
    ) -> Self:
        """The table whose column `column`, of texts or categorical, is categorical with
        exactly the levels `levels`, in their order::

            visits.set_levels("arm", ["placebo", "low", "high"])

        Each cell keeps its text, and a missing cell stays missing. A level that cells hold must be
        in `levels`; one that no cell holds is removed, with a message. A call without
        `levels` is refused with the levels or the texts that the column holds. The levels
        that the class declares cannot change. `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self, "set_levels", column=column, levels=levels, verbosity=verbosity
        )

    def nan_to_missing(
        self, columns: str | Sequence[str] | None = None, *, verbosity: int = 1
    ) -> Table:
        """The table where each `nan` of the columns `columns` is a missing value; without
        `columns`, that of every column of doubles::

            visits.nan_to_missing("ratio")

        A message states the number of the cells in each column. The type of each column
        changed admits missing values, also where it holds no `nan`. Where the class declares
        one of them without `allow_missing=True`, the result is of the type `R8::Raven`, and
        a message names the column. A column of no numbers is refused. `verbosity=0` silences
        the messages.
        """
        return _core.table_verb(
            self, "nan_to_missing", columns=columns, verbosity=verbosity
        )

    def omit_missing(
        self, columns: str | Sequence[str] | None = None, *, verbosity: int = 1
    ) -> Self:
        """The rows that have a value in each of the columns `columns`, in their order;
        without `columns`, in every column::

            visits.omit_missing(["age", "crp"])

        A message states the number of the rows left out. The type of each of these columns
        then admits no missing value, but for a column that the class declares. A `nan` is a
        number and stays. `verbosity=0` silences the message.
        """
        return _core.table_verb(
            self, "omit_missing", columns=columns, verbosity=verbosity
        )

    def require_nonmissing(self, columns: str | Sequence[str] | None = None) -> Self:
        """The table, whose columns `columns`, by default every one, must have a value in
        every row::

            visits.require_nonmissing("patient")

        A missing value is refused with its column and its row. The type of each of these
        columns then admits no missing value, but for a column that the class declares. A
        `nan` is a number.
        """
        return _core.table_verb(self, "require_nonmissing", columns=columns)

    def rename_levels(
        self,
        column: str,
        from_: str | Sequence[str],
        to: str | Sequence[str] = (),
        /,
        *,
        verbosity: int = 1,
    ) -> Self:
        """The table whose categorical column `column` has the level `from_` under the name
        `to`; two lists rename several levels, pair by pair::

            visits.rename_levels("arm", ["P", "pbo"], ["placebo", "placebo"])

        Levels of one new name become one level, at the place of the first of them. A new
        name that another level has is refused with the call that merges the two. The levels
        that the class declares cannot change. `verbosity=0` silences the messages.
        """
        names: dict[str, Any] = {"column": column, "from": from_, "to": to}
        return _core.table_verb(self, "rename_levels", **names, verbosity=verbosity)


def keys_of(declaration: _core.TableDeclaration) -> dict[str, Any]:
    """The key of each column by its attribute. An attribute that `Table` has, such as
    `filter`, stays that of `Table`."""
    return {k: v for k, v in declaration.keys.items() if not hasattr(Table, k)}


def class_of(declaration: _core.TableDeclaration) -> TableMeta:
    """The class of a table type that a file declares and no class statement of the
    session does."""
    namespace, _, name = declaration.name.partition("::")
    body = keys_of(declaration) | {
        "__slots__": (),
        "__module__": namespace,
        "__r8_declaration__": declaration,
    }
    made = type.__new__(TableMeta, name, (Table,), body)
    _core.hold_class(made)
    return made


@refusing
def bind[T: Table](
    tables: Sequence[T], *, n_threads: int | None = None, verbosity: int = 1
) -> T:
    """The rows of `tables`, a list, one table after another, as a table of the class of
    the first::

        r8.bind([january, february])

    The tables are of one class and have the same columns. A column that the class
    declares `unique` has each value once in the result as well. `n_threads` is the
    number of threads that the work may use, and `verbosity=0` silences the messages.
    """
    return _core.bind_tables(tables, n_threads=n_threads, verbosity=verbosity)


@refusing
def convert[T: Table](
    x: Table,
    type: type[T],
    *,
    reorder_levels: bool = False,
    convert_zones: bool = False,
    verbosity: int = 1,
) -> T:
    """The table `x` as a table of the class `type`, which checks it whole::

        visits = r8.convert(r8.read("visits.r8d"), Visits)

    A column takes the type that the class declares, where its values admit it, and a
    message states each change. A call that would lose a value or show a sensitive
    column is refused. `reorder_levels` puts the levels of a factor in the declared
    order, and `convert_zones` gives date-times the declared zone at the same instants;
    each is refused otherwise. `verbosity=0` silences the messages.
    """
    return _core.table_verb(
        x,
        "convert",
        type=type,
        reorder_levels=reorder_levels,
        convert_zones=convert_zones,
        verbosity=verbosity,
    )


# A traceback and `help()` name each object by the module that exports it.
Table.__module__ = bind.__module__ = convert.__module__ = "rtemis.r8"
