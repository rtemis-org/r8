# test-173-r8d-values.R
# ::R8::
# 2026- EDG rtemis.org

# The R8 data file, `.r8d`, of a value of a struct or an enum: `r8write()` and
# `r8read()` of every field type.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# `x` written to `file`, which it replaces, and the value read back, the
# message of the read checked.
round_trip <- function(x, file) {
  r8write(x, file, overwrite = TRUE, verbosity = 0L)
  expect_message(y <- r8read(file), "Read ", fixed = TRUE)
  y
}

# The bytes of the file `file`.
file_bytes <- function(file) {
  readBin(file, "raw", file.size(file))
}

# The types of the namespace `ns`: an enum of each kind of variant, a struct,
# and a struct of every field type.
every_field_types <- function(ns) {
  declare_in(ns, {
    Inner <- new_struct("Inner", fields = list(a = type_double()))
    Figure <- new_enum(
      "Figure",
      variants = list(
        Circle = variant(fields = list(r = type_double())),
        Boxed = variant(of = Inner),
        Square = variant()
      )
    )
    Every <- new_struct(
      "Every",
      fields = list(
        l = type_logical(),
        i = type_integer(),
        d = type_double(),
        s = type_character(),
        dt = type_date(),
        t = type_posixct(zone = "UTC"),
        to = type_posixct_open(),
        cv = type_civil_datetime(),
        f = type_factor(levels = c("lo", "hi")),
        fd = type_factor_open(),
        m = type_matrix(type = type_double(allow_missing = TRUE)),
        a = type_array(type = type_integer()),
        v = type_vec(type_integer(allow_missing = TRUE)),
        vs = type_vec(type_character()),
        hm = type_btree_map(type_double()),
        hv = type_btree_map(type_vec(type_integer())),
        om = type_index_map(type_character()),
        j = type_semi_structured(),
        b = type_raw(),
        fig = field(Figure),
        figs = type_vec(Figure),
        inner = field(Inner),
        inners = type_vec(Inner),
        opt = type_double(allow_missing = TRUE),
        tb = type_table(
          columns = list(
            id = column(type_character(), unique = TRUE),
            n = type_integer(allow_missing = TRUE)
          ),
          open = TRUE
        )
      )
    )
    environment()
  })
}

# A value of `Every` of the types `e`, with missing elements and empty
# vectors.
every_field <- function(e) {
  e$Every(
    l = TRUE,
    i = -3L,
    d = -Inf,
    s = "\u00e9t\u00e9",
    dt = as.Date(19782),
    t = as.POSIXct(1.5, tz = "UTC"),
    to = as.POSIXct(100, tz = "Asia/Tokyo"),
    cv = r8as_civil("2024-01-01 10:00:00.25"),
    f = factor(c("hi", "lo", "hi"), levels = c("lo", "hi")),
    fd = factor(c("b", "a", "b")),
    m = matrix(c(1, NA, 3, 4), 2, dimnames = list(c("r1", "r2"), NULL)),
    a = array(1:8, c(2L, 2L, 2L)),
    v = c(1L, NA, 3L),
    vs = character(0),
    hm = c(a = 1, b = 2),
    hv = list(a = 1:2, b = integer(0)),
    om = list(z = "first", a = "second"),
    j = list(
      empty = stats::setNames(list(), character(0)),
      k = list(1, "two", NULL)
    ),
    b = as.raw(c(0, 1, 250)),
    fig = e$Figure@Circle(r = 2),
    figs = list(e$Figure@Square, e$Figure@Boxed(a = 1), e$Figure@Circle(r = 0)),
    inner = e$Inner(a = 1),
    inners = list(e$Inner(a = 1), e$Inner(a = 2)),
    opt = NA,
    tb = data.frame(id = c("a", "b"), n = c(1L, NA), score = c(0.5, 0.9))
  )
}

# The types of the namespace `ns`: a trait and its implementors, a struct
# and a struct that extends it, and a struct of fields of type_dyn() and
# type_subtype().
dyn_field_types <- function(ns) {
  declare_in(ns, {
    Model <- new_trait(
      "Model",
      methods = list(label = trait_method(params(x)))
    )
    Linear <- new_struct(
      "Linear",
      fields = list(coef = type_vec(type_double()))
    )
    Color <- new_enum(
      "Color",
      variants = list(Red = variant(), Blue = variant())
    )
    impl(Model, target = Linear, methods = list(label = function(x) "linear"))
    impl(Model, target = Color, methods = list(label = function(x) "color"))
    Base <- new_struct("Base", fields = list(a = type_double()))
    Derived <- new_struct(
      "Derived",
      fields = list(b = type_double()),
      extends = Base
    )
    Holder <- new_struct(
      "Holder",
      fields = list(
        model = optional(type_dyn(Model)),
        models = type_vec(type_dyn(Model)),
        base = type_subtype(Base)
      )
    )
    environment()
  })
}

test_that("a struct of every field type reads back identical, and writes again as the same bytes", {
  file <- tempfile(fileext = ".r8d")
  again <- tempfile(fileext = ".r8d")
  on.exit(unlink(c(file, again)), add = TRUE)
  x <- every_field(every_field_types("r8d_every"))
  y <- round_trip(x, file)
  expect_identical(y, x)
  r8write(y, again, verbosity = 0L)
  expect_identical(file_bytes(again), file_bytes(file))
})

test_that("a type_semi_structured() value reads back with its integers, doubles, and sorted names", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  J <- declare_in(
    "r8d_semi",
    new_struct("J", fields = list(j = type_semi_structured()))
  )
  x <- J(j = list(a = 12L, b = 12, c = list(TRUE, "s", NULL, list(z = -1L))))
  y <- round_trip(x, file)
  expect_identical(y, x)
  expect_identical(y$j$a, 12L)
  expect_identical(y$j$b, 12)
  expect_identical(r8hash(y), r8hash(x))
})

test_that("an enum value at the root reads back identical, of each kind of variant", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- every_field_types("r8d_enum")
  for (x in list(
    e$Figure@Square,
    e$Figure@Circle(r = 1),
    e$Figure@Boxed(a = 2)
  )) {
    y <- round_trip(x, file)
    expect_identical(y, x)
    expect_identical(r8variant_name(y), r8variant_name(x))
  }
})

test_that("type_dyn() and type_subtype() values read back with their types", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- dyn_field_types("r8d_dyn")
  x <- e$Holder(
    model = e$Color@Blue,
    models = list(e$Linear(coef = c(1, -2)), e$Color@Red),
    base = e$Derived(a = 1, b = 2)
  )
  y <- round_trip(x, file)
  expect_identical(y, x)
  expect_s3_class(y$base, "r8d_dyn::Derived")
  expect_s3_class(y$models[[1]], "r8d_dyn::Linear")
  y <- round_trip(e$Holder(models = list(), base = e$Base(a = 0)), file)
  expect_null(y$model)
  expect_identical(y$models, list())
})

test_that("a sparse matrix reads back as the same dgCMatrix", {
  skip_if_not_installed("Matrix")
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  Counts <- declare_in(
    "r8d_sparse",
    new_struct("Counts", fields = list(x = type_sparse_matrix()))
  )
  m <- getExportedValue("Matrix", "sparseMatrix")(
    i = c(1L, 3L, 2L),
    j = c(1L, 1L, 2L),
    x = c(1.5, 2, 3),
    dims = c(3L, 2L)
  )
  x <- Counts(x = m)
  y <- round_trip(x, file)
  expect_identical(y, x)
  expect_s4_class(y$x, "dgCMatrix")
  dimnames(m) <- list(NULL, c("age", "dose"))
  x <- Counts(x = m)
  expect_identical(round_trip(x, file), x)
})

test_that("r8read() refuses columns of a file that holds no table, and suggests the whole value", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- every_field_types("r8d_columns")
  r8write(e$Inner(a = 1), file, verbosity = 0L)
  e <- refuses(r8read(file, columns = "a"), "columns_of_no_table")
  expect_match(
    conditionMessage(e),
    "`columns` chooses columns of a table, and `file` holds a value of `r8d_columns::Inner`.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "r8read(file)", fixed = TRUE)
})

scenario(
  "C10",
  "a value of a struct written as an R8 data file reads back the same",
  situation = "A user saves a value of a package's struct, which holds scalars, vectors, maps, matrices, enum values, nested structs, a semi-structured value, and a table, with `r8write()`, and reads it in a later session with `r8read()`.",
  risk = "A field comes back of another class or storage, a map in another order, a matrix without its names, or a nested value or an enum value without its type or its variant.",
  result = "The value reads back `identical()` to the value written, and a file written again from it holds the same bytes.",
  code = {
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    x <- every_field(every_field_types("r8d_saved"))
    r8write(x, file, verbosity = 0L)
    expect_message(y <- r8read(file), "as r8d_saved::Every", fixed = TRUE)
    for (n in names(x)) {
      expect_identical(y[[n]], x[[n]], info = n)
    }
    expect_identical(y, x)
  }
)

scenario(
  "C11",
  "a struct written under an earlier declaration reads as a value made under it",
  situation = "A user writes a value of a package's struct with `r8write()`; the package then adds a field with a default to the struct, and the user reads the file.",
  risk = "The fields are read under the new declaration, which they were not written under, and a value without the new field passes as one of the new struct.",
  result = "The value is made under the declaration that the file holds, as `readRDS()` gives a saved value; the message of the read says so, and `r8update()` converts it.",
  code = {
    declare_fit <- function(extra) {
      declare_in("r8d_fit", {
        new_struct(
          "Fit",
          fields = c(list(coef = type_vec(type_double())), extra)
        )
      })
    }
    Fit <- declare_fit(list())
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    r8write(Fit(coef = c(1, 2)), file, verbosity = 0L)
    declare_fit(list(
      note = field(type_character(allow_missing = TRUE), default = NA)
    ))
    expect_message(
      v <- r8read(file),
      "the declaration in this session has the field `note` with a default, and the other has not; r8update() converts it to the declaration in this session",
      fixed = TRUE
    )
    u <- r8update(v)
    expect_identical(u$coef, c(1, 2))
    expect_identical(u$note, NA_character_)
  }
)

scenario(
  "C12",
  "values of types that two files declare differently read and write again, whichever file was read first",
  situation = "A user reads two `.r8d` files written under two declarations of a package's enum, each holding its value in a `type_dyn()` field, while the session holds a third declaration, and writes each value again.",
  risk = "The second value is written under the declarations of the first file read, and its enum value is refused or written under the other declaration's variants.",
  result = "Each value is made under the declarations of its own file, and writes again and reads back `identical()` to the value read.",
  code = {
    declare_colors <- function(colors, extra = list()) {
      declare_in("r8d_two", {
        Model <- new_trait(
          "Model",
          methods = list(label = trait_method(params(x)))
        )
        Color <- new_enum(
          "Color",
          variants = stats::setNames(
            lapply(colors, function(c) variant()),
            colors
          )
        )
        impl(Model, target = Color, methods = list(label = function(x) "color"))
        Holder <- new_struct(
          "Holder",
          fields = c(list(models = type_vec(type_dyn(Model))), extra)
        )
        environment()
      })
    }
    files <- replicate(3L, tempfile(fileext = ".r8d"))
    on.exit(unlink(files), add = TRUE)
    e <- declare_colors(c("Red", "Blue"))
    r8write(e$Holder(models = list(e$Color@Blue)), files[[1L]], verbosity = 0L)
    e <- declare_colors(c("Red", "Green"))
    r8write(
      e$Holder(models = list(e$Color@Green)),
      files[[2L]],
      verbosity = 0L
    )
    declare_colors("Red", list(n = type_integer(allow_missing = TRUE)))
    expect_message(
      first <- r8read(files[[1L]]),
      "was made with another declaration of"
    )
    expect_message(
      second <- r8read(files[[2L]]),
      "was made with another declaration of"
    )
    expect_identical(r8variant_name(second$models[[1L]]), "Green")
    r8write(second, files[[3L]], verbosity = 0L)
    expect_message(
      again <- r8read(files[[3L]]),
      "was made with another declaration of"
    )
    expect_identical(again, second)
    r8write(first, files[[3L]], overwrite = TRUE, verbosity = 0L)
    expect_message(
      again <- r8read(files[[3L]]),
      "was made with another declaration of"
    )
    expect_identical(again, first)
  }
)

scenario(
  "F33",
  "a value in a host-only field is refused by r8write(), which writes no file",
  situation = "A user writes a value of a struct whose host-only field holds a fitted model with `r8write()`.",
  risk = "The file is written without the model, and a later read gives a value that lacks it without a word.",
  result = "The write is refused with an error that names the field and suggests `r8write_rds()`, which keeps the model, or the value with the field absent, which writes; no file is written.",
  code = {
    Fit <- declare_in("r8d_host", {
      new_struct(
        "Fit",
        fields = list(
          n = type_integer(),
          model = field(optional(host_class("lm")), context = TRUE)
        )
      )
    })
    file <- tempfile(fileext = ".r8d")
    on.exit(unlink(file), add = TRUE)
    fit <- stats::lm(dist ~ speed, data = datasets::cars)
    e <- refuses(r8write(Fit(n = 1L, model = fit), file), "r8d_host_only")
    expect_match(conditionMessage(e), "`/model`", fixed = TRUE)
    expect_match(
      conditionMessage(e),
      "r8write_rds(Fit(n = 1L, model = fit), file = file)",
      fixed = TRUE
    )
    expect_false(file.exists(file))
    x <- Fit(n = 1L)
    expect_identical(round_trip(x, file), x)
  }
)

# A struct whose `type_dyn()` fields hold values of `Linear`, of the fields
# `slope` and those of `extra`: the declaration of `Holder` is the same
# whatever `Linear` declares.
linear_holder <- function(ns, extra = list()) {
  declare_in(ns, {
    Model <- new_trait(
      "Model",
      methods = list(label = trait_method(params(x)))
    )
    Linear <- new_struct(
      "Linear",
      fields = c(list(slope = type_double()), extra)
    )
    impl(Model, target = Linear, methods = list(label = function(x) "linear"))
    Holder <- new_struct(
      "Holder",
      fields = list(model = type_dyn(Model), models = type_vec(type_dyn(Model)))
    )
    Study <- new_struct("Study", fields = list(holders = type_vec(Holder)))
    environment()
  })
}

test_that("a write keeps the fields of a value of another declaration inside one of the registered declaration", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  before <- linear_holder("r8d_within", list(note = type_character()))
  linear <- before$Linear(slope = 1, note = "kept")
  x <- before$Holder(model = linear, models = list(linear))
  study <- before$Study(holders = list(x))
  now <- linear_holder("r8d_within")
  y <- round_trip(x, file)
  expect_identical(y$model$note, "kept")
  expect_identical(y$models[[1L]]$note, "kept")
  # A type whose own fields name every type reaches the type_dyn() fields of
  # `Holder`.
  z <- round_trip(study, file)
  expect_identical(z$holders[[1L]]$model$note, "kept")
  # A file holds one declaration of each type.
  x$models <- list(now$Linear(slope = 2))
  e <- refuses(r8write(x, file, overwrite = TRUE), "r8d_value")
  expect_match(
    conditionMessage(e),
    "it holds values of `r8d_within::Linear` made under two declarations",
    fixed = TRUE
  )
})

test_that("the message of a read names each concrete type whose declaration differs", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- linear_holder("r8d_concrete", list(note = type_character()))
  linear <- e$Linear(slope = 1, note = "a")
  r8write(e$Holder(model = linear, models = list(linear)), file, verbosity = 0L)
  linear_holder("r8d_concrete")
  m <- expect_message(r8read(file), class = "r8_info_file_read")
  text <- conditionMessage(m)
  expect_match(
    text,
    "another declaration of `r8d_concrete::Linear`",
    fixed = TRUE
  )
  expect_no_match(
    text,
    "another declaration of `r8d_concrete::Holder`",
    fixed = TRUE
  )
  # Two values of one declaration are one line.
  expect_length(gregexpr("another declaration", text, fixed = TRUE)[[1L]], 1L)
})

test_that("a list and a map of a struct without fields read back identical", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  e <- declare_in("r8d_marks", {
    Marker <- new_struct("Marker")
    Marks <- new_struct(
      "Marks",
      fields = list(
        named = type_index_map(Marker),
        marks = type_vec(Marker)
      )
    )
    environment()
  })
  mark <- e$Marker()
  x <- e$Marks(named = list(a = mark, b = mark), marks = list(mark, mark, mark))
  expect_identical(round_trip(x, file), x)
})

test_that("a write that fails leaves the file that exists as it was, and no new file", {
  Fit <- declare_in("r8d_failed", {
    new_struct(
      "Fit",
      fields = list(
        n = type_integer(),
        model = field(optional(host_class("lm")), context = TRUE)
      )
    )
  })
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- file.path(dir, "fit.r8d")
  r8write(Fit(n = 1L), file, verbosity = 0L)
  before <- file_bytes(file)
  fit <- stats::lm(dist ~ speed, data = datasets::cars)
  # The value is refused while the new file is written.
  refuses(
    r8write(Fit(n = 2L, model = fit), file, overwrite = TRUE),
    "r8d_host_only"
  )
  expect_identical(file_bytes(file), before)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "fit.r8d")
})

test_that("a read states each declaration that is not the registered one on a line of its own", {
  declared <- function(extra) {
    declare_in("r8dtwo", {
      Place <- new_struct("Place", fields = list(id = type_integer()))
      list(
        Site = new_struct("Site", fields = extra, extends = Place),
        Lab = new_struct("Lab", fields = extra, extends = Place),
        Visit = new_struct(
          "Visit",
          fields = list(site = type_subtype(Place), lab = type_subtype(Place))
        )
      )
    })
  }
  first <- declared(list())
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  x <- first$Visit(site = first$Site(id = 1L), lab = first$Lab(id = 2L))
  r8write(x, file, verbosity = 0L)
  declared(list(
    arm = field(type_character(allow_missing = TRUE), default = NA)
  ))
  m <- expect_message(r8read(file), class = "r8_info_file_read")
  lines <- strsplit(conditionMessage(m), "\n", fixed = TRUE)[[1L]]
  expect_length(lines, 3L)
  expect_match(
    lines[[2L]],
    "^  The value was made with another declaration of `r8dtwo::Lab`"
  )
  expect_match(
    lines[[3L]],
    "^  The value was made with another declaration of `r8dtwo::Site`"
  )
  expect_no_match(conditionMessage(m), "\\n", fixed = TRUE)
  seen <- NULL
  hook <- list(message = function(event) seen <<- event)
  with_opts(list(r8.progress = hook), r8read(file))
  expect_identical(
    untimed(seen[["text"]]),
    untimed(paste0(m$headline, "\n", m$detail))
  )
})

# `Site` in the namespace `ns`, with the fields `more` beside its `id`, a
# descendant of `parent`, the name of a struct, where `extends` states one.
declare_site <- function(ns, extends = NULL, more = list()) {
  declare_in(ns, {
    Area <- new_struct("Area", fields = list(id = type_integer()))
    Place <- new_struct("Place", fields = list(), extends = Area)
    Site <- if (is.null(extends)) {
      new_struct("Site", fields = c(list(id = type_integer()), more))
    } else {
      new_struct("Site", fields = more, extends = get(extends))
    }
    Trip <- new_struct(
      "Trip",
      fields = list(
        site = Site,
        back = optional(Site),
        others = type_vec(Site),
        any = optional(type_subtype(Area))
      )
    )
    environment()
  })
}

test_that("a value of another declaration keeps its ancestors through a .r8d file, as through an RDS file", {
  file <- tempfile(fileext = ".r8d")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(c(file, rds)), add = TRUE)
  before <- declare_site("r8d_kin", "Place")
  site <- before$Site(id = 1L)
  trip <- before$Trip(site = site, others = list(site), any = site)
  r8write_rds(trip, rds, verbosity = 0L)
  r8write(trip, file, verbosity = 0L)
  declare_site(
    "r8d_kin",
    "Place",
    list(arm = field(type_character(allow_missing = TRUE), default = NA))
  )
  kin <- c("r8d_kin::Site", "r8d_kin::Place", "r8d_kin::Area", "r8_value")
  for (x in list(trip, readRDS(rds), r8read(file, verbosity = 0L))) {
    expect_identical(x, trip)
    for (s in list(x$site, x$others[[1L]], x$any)) {
      expect_s3_class(s, kin, exact = TRUE)
    }
    # The value is written after the change with the ancestors that it has.
    y <- round_trip(x, file)
    expect_s3_class(y$site, kin, exact = TRUE)
  }
  y <- round_trip(site, file)
  expect_s3_class(y, kin, exact = TRUE)
  said <- conditionMessage(expect_message(r8read(file)))
  expect_match(
    said,
    "the declaration in this session has the field `arm` with a default, and the other has not",
    fixed = TRUE
  )
  expect_no_match(said, "ancestors", fixed = TRUE)
})

test_that("a read and a write state a change of the ancestors alone, and keep those of the value", {
  file <- tempfile(fileext = ".r8d")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(c(file, rds)), add = TRUE)
  moved <- "the ancestors of `r8d_moved::Site` were %s, and are %s"
  change <- function(from, to, was, is, class) {
    before <- declare_site("r8d_moved", from)
    site <- before$Site(id = 1L)
    trip <- before$Trip(site = site, others = list())
    r8write_rds(site, rds, overwrite = TRUE, verbosity = 0L)
    r8write(site, file, overwrite = TRUE, verbosity = 0L)
    declare_site("r8d_moved", to)
    said <- sprintf(moved, was, is)
    expect_message(x <- r8read(file), said, fixed = TRUE)
    expect_s3_class(x, class, exact = TRUE)
    expect_identical(x, readRDS(rds))
    expect_message(
      u <- r8update(x, verbosity = 2L),
      said,
      fixed = TRUE
    )
    expect_identical(u, r8update(readRDS(rds), verbosity = 0L))
    # A write after the change, of `site` alone and within a value of the
    # registered declaration.
    expect_s3_class(round_trip(site, file), class, exact = TRUE)
    r8write(trip, file, overwrite = TRUE, verbosity = 0L)
    expect_message(y <- r8read(file), said, fixed = TRUE)
    expect_identical(y, trip)
    expect_s3_class(y$site, class, exact = TRUE)
  }
  none <- c("r8d_moved::Site", "r8_value")
  place <- c(
    "r8d_moved::Site",
    "r8d_moved::Place",
    "r8d_moved::Area",
    "r8_value"
  )
  names <- "r8d_moved::Place, r8d_moved::Area"
  change(NULL, "Place", "none", names, none)
  change("Place", NULL, names, "none", place)
  change("Place", "Area", names, "r8d_moved::Area", place)
})

test_that("a write refuses values of one struct with two lists of ancestors", {
  file <- tempfile(fileext = ".r8d")
  on.exit(unlink(file), add = TRUE)
  before <- declare_site("r8d_kins")
  x <- before$Trip(site = before$Site(id = 1L), others = list())
  now <- declare_site("r8d_kins", "Area")
  x$others <- list(now$Site(id = 2L))
  e <- refuses(r8write(x, file), "r8d_value")
  expect_match(
    conditionMessage(e),
    "it holds values of `r8d_kins::Site` made under two declarations, one with no ancestors and one with the ancestors `r8d_kins::Area`",
    fixed = TRUE
  )
  expect_false(file.exists(file))
})

scenario(
  "C13",
  "a saved typed function checks its own declaration, or is refused",
  situation = "A user saves typed functions declared at the console, and reads them in a session that has not declared them, and then declares one of them with another bound.",
  risk = "The saved function checks its argument against the bound of the other declaration and runs its own body.",
  result = "The saved functions register their declarations and run; after the other declaration, the saved function is refused.",
  how = "installed",
  code = {
    file <- tempfile(fileext = ".rds")
    on.exit(unlink(file))
    saved <- declare_in("fn_saved", {
      list(
        new_function("typed", function(x = arg(type_double(max = 10))) x),
        new_function("returns", function(x) x, return_type = type_double())
      )
    })
    saveRDS(saved, file)
    out <- said(
      NULL,
      c(
        sprintf("f <- readRDS(%s)", deparse(file)),
        "library(R8)",
        "say('carried', c(f[[1]](4), f[[2]](4)))",
        "options(r8.namespace = 'fn_saved')",
        "g <- new_function('typed', function(x = arg(type_double(max = 5))) x)",
        "say('other', tryCatch(f[[1]](4), r8_error_function_declared_again = function(e) 'refused'))",
        "say('current', g(4))"
      )
    )
    expect_said(out, carried = "^4 4$", other = "^refused$", current = "^4$")
  }
)
