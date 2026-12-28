# r8-types.R
# ::r8pkgR::
# R8::r8document_rust() writes this file from the R8 declarations in
# the package's Rust code, and replaces it when they change.

#' Signal
#'
#' A named series of values.
#'
#' The struct `pkgr::Signal`, declared in Rust.
#'
#' @param name The name.
#' @param values The values.
#' @return A `pkgr::Signal` value.
#' @export
Signal <- R8::new_struct(
  "Signal",
  fields = list(
    name = R8::field(R8::type_character(), description = "The name."),
    values = R8::field(
      R8::type_vec(R8::type_double()),
      description = "The values."
    )
  ),
  description = "A named series of values.",
  version = 1L,
  storage = "rust"
)

#' Split
#'
#' A train and test split of case indices.
#'
#' The struct `pkgr::Split`, declared in Rust.
#'
#' @param train The indices of the training cases.
#' @param test The indices of the test cases.
#' @return A `pkgr::Split` value.
#' @export
Split <- R8::new_struct(
  "Split",
  fields = list(
    train = R8::field(
      R8::type_vec(R8::type_integer()),
      description = "The indices of the training cases."
    ),
    test = R8::field(
      R8::type_vec(R8::type_integer()),
      description = "The indices of the test cases."
    )
  ),
  description = "A train and test split of case indices.",
  version = 1L
)

#' Resampler
#'
#' A resampling method.
#'
#' The enum `pkgr::Resampler`, declared in Rust.
#'
#' @return The type object of `pkgr::Resampler`.
#' @export
Resampler <- R8::new_enum(
  "Resampler",
  variants = list(
    KFold = R8::variant(
      fields = list(
        k = R8::field(R8::type_integer(), description = "The number of folds."),
        seed = R8::field(R8::type_integer(), description = "The random seed.")
      ),
      description = "K-fold cross-validation."
    ),
    Bootstrap = R8::variant(
      fields = list(
        n = R8::field(
          R8::type_integer(),
          description = "The number of resamples."
        )
      ),
      description = "Bootstrap resampling."
    ),
    Fixed = R8::variant(
      fields = list(
        train = R8::field(
          R8::type_vec(R8::type_integer()),
          description = "The indices of the training cases."
        )
      ),
      description = "A fixed set of training cases."
    ),
    Custom = R8::variant(of = Split, description = "A given split."),
    Loocv = R8::variant(description = "Leave-one-out cross-validation.")
  ),
  description = "A resampling method.",
  tag = "type",
  version = 1L,
  storage = "rust"
)

#' Probe
#'
#' A field of every Rust field type, with constraints, a default, and rules.
#'
#' The struct `pkgr::Probe`, declared in Rust.
#'
#' @param ratio A fraction.
#' @param count A count.
#' @param flag A flag.
#' @param label A lowercase label.
#' @param seed An optional seed.
#' @param weights Weights.
#' @param index Case indices.
#' @param bytes Bytes.
#' @param mask A mask.
#' @return A `pkgr::Probe` value.
#' @export
Probe <- R8::new_struct(
  "Probe",
  fields = list(
    ratio = R8::field(
      R8::type_double(min = 0, max = 1),
      description = "A fraction."
    ),
    count = R8::field(
      R8::type_integer(min = 1L),
      default = 10L,
      description = "A count."
    ),
    flag = R8::field(R8::type_logical(), description = "A flag."),
    label = R8::field(
      R8::type_character(pattern = "^[a-z]+$"),
      description = "A lowercase label."
    ),
    seed = R8::field(
      R8::type_integer(allow_missing = TRUE),
      default = NA,
      description = "An optional seed."
    ),
    weights = R8::field(
      R8::type_vec(R8::type_double()),
      description = "Weights."
    ),
    index = R8::field(
      R8::type_vec(R8::type_integer()),
      description = "Case indices."
    ),
    bytes = R8::field(R8::type_raw(), description = "Bytes."),
    mask = R8::field(R8::type_vec(R8::type_logical()), description = "A mask.")
  ),
  description = "A field of every Rust field type, with constraints, a default, and rules.",
  version = 1L,
  rules = list(
    R8::rule(
      seed < count,
      when = !is.na(seed),
      description = "The seed is below the count.",
      id = "seed_below_count"
    ),
    R8::rule(
      length(weights) == length(index),
      description = "There is one weight per index.",
      id = "weights_match_index"
    )
  ),
  storage = "rust"
)

#' Interval
#'
#' A numeric interval.
#'
#' The struct `pkgr::Interval`, declared in Rust.
#'
#' @param lo The lower end.
#' @param hi The upper end.
#' @param unit The unit of the ends.
#' @return A `pkgr::Interval` value.
#' @export
Interval <- R8::new_struct(
  "Interval",
  fields = list(
    lo = R8::field(R8::type_double(), description = "The lower end."),
    hi = R8::field(
      R8::type_double(),
      default = 1,
      description = "The upper end."
    ),
    unit = R8::field(
      R8::type_character(allow_missing = TRUE),
      default = NA,
      description = "The unit of the ends."
    )
  ),
  description = "A numeric interval.",
  version = 1L,
  rules = list(
    R8::rule(lo <= hi, id = "ordered")
  ),
  storage = "rust"
)

#' Band
#'
#' A labeled interval with weights.
#'
#' The struct `pkgr::Band`, declared in Rust.
#'
#' @param lo The lower end.
#' @param hi The upper end.
#' @param unit The unit of the ends.
#' @param label The label.
#' @param weights The weights.
#' @return A `pkgr::Band` value.
#' @export
Band <- R8::new_struct(
  "Band",
  fields = list(
    label = R8::field(R8::type_character(), description = "The label."),
    weights = R8::field(
      R8::type_vec(R8::type_double()),
      description = "The weights."
    )
  ),
  description = "A labeled interval with weights.",
  version = 1L,
  rules = list(
    R8::rule(label != "", id = "labeled")
  ),
  extends = Interval,
  defaults = list(lo = 0, unit = "cm"),
  storage = "rust"
)

#' Strip
#'
#' A numbered band without a default unit.
#'
#' The struct `pkgr::Strip`, declared in Rust.
#'
#' @param lo The lower end.
#' @param hi The upper end.
#' @param unit The unit of the ends.
#' @param label The label.
#' @param weights The weights.
#' @param number The number.
#' @return A `pkgr::Strip` value.
#' @export
Strip <- R8::new_struct(
  "Strip",
  fields = list(
    number = R8::field(
      R8::type_integer(min = 1L),
      default = 1L,
      description = "The number."
    )
  ),
  description = "A numbered band without a default unit.",
  version = 1L,
  extends = Band,
  defaults = list(unit = NA),
  storage = "rust"
)

#' Square
#'
#' A square.
#'
#' The struct `pkgr::Square`, declared in Rust.
#'
#' @param side The side.
#' @param name The name.
#' @return A `pkgr::Square` value.
#' @export
Square <- R8::new_struct(
  "Square",
  fields = list(
    side = R8::field(R8::type_double(min = 0), description = "The side."),
    name = R8::field(
      R8::type_character(),
      default = "square",
      description = "The name."
    )
  ),
  description = "A square.",
  version = 1L,
  storage = "rust"
)

#' Figure
#'
#' A plane figure with a name of its own.
#'
#' The trait `pkgr::Figure`, declared in Rust.
#'
#' @return The trait object.
#' @export
Figure <- R8::new_trait(
  "Figure",
  methods = list(
    area = R8::trait_method(
      R8::params(x),
      description = "The area.",
      return_type = R8::type_double()
    ),
    scaled = R8::trait_method(
      R8::params(x, by = R8::arg(R8::type_double(exclusive_min = 0))),
      description = "The figure scaled by a factor.",
      return_type = "Self"
    )
  ),
  description = "A plane figure with a name of its own.",
  tag = "figure",
  required_fields = list(
    name = R8::field(R8::type_character(), description = "The name.")
  )
)

#' area
#'
#' The area.
#'
#' A generic of the trait `pkgr::Figure`.
#'
#' @param x A value, whose type selects the method.
#' @return The result of the method: double.
#' @export
area <- Figure@area

#' scaled
#'
#' The figure scaled by a factor.
#'
#' A generic of the trait `pkgr::Figure`.
#'
#' @param x A value, whose type selects the method.
#' @param by The factor.
#' @return A value of the type of `x`.
#' @export
scaled <- Figure@scaled

#' Panel
#'
#' A panel of a plot.
#'
#' The struct `pkgr::Panel`, declared in Rust.
#'
#' @param range The range.
#' @param inset The band of an inset.
#' @param frame The frame.
#' @param method The resampling method.
#' @param figure The figure.
#' @return A `pkgr::Panel` value.
#' @export
Panel <- R8::new_struct(
  "Panel",
  fields = list(
    range = R8::field(R8::type_subtype(Interval), description = "The range."),
    inset = R8::field(
      R8::optional(R8::type_subtype(Band)),
      description = "The band of an inset."
    ),
    frame = R8::field(Interval, description = "The frame."),
    method = R8::field(
      R8::optional(Resampler),
      description = "The resampling method."
    ),
    figure = R8::field(R8::type_dyn(Figure), description = "The figure.")
  ),
  description = "A panel of a plot.",
  version = 1L,
  storage = "rust"
)

#' Count
#'
#' A count of pairs.
#'
#' The struct `pkgr::Count`, declared in Rust.
#'
#' @param n The count, even.
#' @return A `pkgr::Count` value.
#' @export
Count <- R8::new_struct(
  "Count",
  fields = list(
    n = R8::field(R8::type_integer(), description = "The count, even.")
  ),
  description = "A count of pairs.",
  version = 1L,
  storage = "rust"
)

#' Batch
#'
#' A labeled count, whose upcast to `Count` calls the codec of `Count`.
#'
#' The struct `pkgr::Batch`, declared in Rust.
#'
#' @param n The count, even.
#' @param label The label.
#' @return A `pkgr::Batch` value.
#' @export
Batch <- R8::new_struct(
  "Batch",
  fields = list(
    label = R8::field(R8::type_character(), description = "The label.")
  ),
  description = "A labeled count, whose upcast to `Count` calls the codec of `Count`.",
  version = 1L,
  extends = Count,
  storage = "rust"
)

#' Tally
#'
#' A tally of one count of any subtype.
#'
#' The struct `pkgr::Tally`, declared in Rust.
#'
#' @param count The count.
#' @param note A note, a field that holds no value.
#' @return A `pkgr::Tally` value.
#' @export
Tally <- R8::new_struct(
  "Tally",
  fields = list(
    count = R8::field(R8::type_subtype(Count), description = "The count."),
    note = R8::field(
      R8::type_character(allow_missing = TRUE),
      default = NA,
      description = "A note, a field that holds no value."
    )
  ),
  description = "A tally of one count of any subtype.",
  version = 1L,
  storage = "rust"
)

#' Reading
#'
#' One number.
#'
#' The struct `pkgr::Reading`, declared in Rust.
#'
#' @param value The number.
#' @return A `pkgr::Reading` value.
#' @export
Reading <- R8::new_struct(
  "Reading",
  fields = list(
    value = R8::field(R8::type_double(), description = "The number.")
  ),
  description = "One number.",
  version = 1L,
  storage = "rust"
)

#' Readings
#'
#' Ten numbers.
#'
#' The struct `pkgr::Readings`, declared in Rust.
#'
#' @param a The number `a`.
#' @param b The number `b`.
#' @param c The number `c`.
#' @param d The number `d`.
#' @param e The number `e`.
#' @param f The number `f`.
#' @param g The number `g`.
#' @param h The number `h`.
#' @param i The number `i`.
#' @param j The number `j`.
#' @return A `pkgr::Readings` value.
#' @export
Readings <- R8::new_struct(
  "Readings",
  fields = list(
    a = R8::field(R8::type_double(), description = "The number `a`."),
    b = R8::field(R8::type_double(), description = "The number `b`."),
    c = R8::field(R8::type_double(), description = "The number `c`."),
    d = R8::field(R8::type_double(), description = "The number `d`."),
    e = R8::field(R8::type_double(), description = "The number `e`."),
    f = R8::field(R8::type_double(), description = "The number `f`."),
    g = R8::field(R8::type_double(), description = "The number `g`."),
    h = R8::field(R8::type_double(), description = "The number `h`."),
    i = R8::field(R8::type_double(), description = "The number `i`."),
    j = R8::field(R8::type_double(), description = "The number `j`.")
  ),
  description = "Ten numbers.",
  version = 1L,
  storage = "rust"
)

#' Marks
#'
#' An integer, integers, and logicals.
#'
#' The struct `pkgr::Marks`, declared in Rust.
#'
#' @param n The integer.
#' @param index The integers.
#' @param mask The logicals.
#' @param part The part, where there is one.
#' @return A `pkgr::Marks` value.
#' @export
Marks <- R8::new_struct(
  "Marks",
  fields = list(
    n = R8::field(R8::type_integer(), description = "The integer."),
    index = R8::field(
      R8::type_vec(R8::type_integer()),
      description = "The integers."
    ),
    mask = R8::field(
      R8::type_vec(R8::type_logical()),
      description = "The logicals."
    ),
    part = R8::field(
      R8::type_double(allow_missing = TRUE),
      description = "The part, where there is one."
    )
  ),
  description = "An integer, integers, and logicals.",
  version = 1L,
  storage = "rust"
)

#' Station
#'
#' A place with its reading.
#'
#' The struct `pkgr::Station`, declared in Rust.
#'
#' @param reading The reading.
#' @return A `pkgr::Station` value.
#' @export
Station <- R8::new_struct(
  "Station",
  fields = list(
    reading = R8::field(Reading, description = "The reading.")
  ),
  description = "A place with its reading.",
  version = 1L,
  storage = "rust"
)

#' Score
#'
#' The score of a test.
#'
#' The struct `pkgr::Score`, declared in Rust.
#'
#' @param points The points.
#' @param grade The grade.
#' @return A `pkgr::Score` value.
#' @export
Score <- R8::new_struct(
  "Score",
  fields = list(
    points = R8::field(R8::type_double(), description = "The points."),
    grade = R8::field(
      R8::type_factor(levels = c("pass", "fail")),
      description = "The grade."
    )
  ),
  description = "The score of a test.",
  version = 1L,
  storage = "rust"
)

#' shifted
#'
#' Moves a value.
#'
#' The generic `pkgr::shifted`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param by The distance, in the unit of the value.
#' @return A value of the type of `x`.
#' @export
shifted <- R8::generic(
  "shifted",
  R8::params(x, by = R8::arg(R8::type_double(), 1)),
  description = "Moves a value.",
  return_type = "Self"
)

#' meets
#'
#' How two values meet. The result names the impl and the values that it read.
#'
#' The generic `pkgr::meets`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param y The other value.
#' @param by A number.
#' @return The result of the method: character.
#' @export
meets <- R8::generic(
  "meets",
  R8::params(x, y, by = R8::arg(R8::type_double())),
  description = "How two values meet. The result names the impl and the values that it read.",
  dispatch = c("x", "y"),
  return_type = R8::type_character()
)

#' label<-
#'
#' Another label. The impl for `Band` and every struct that extends it keeps the type.
#'
#' The generic `pkgr::with_label`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param value The label.
#' @return The value with the replacement, of its type.
#' @export
`label<-` <- R8::generic(
  "label<-",
  R8::params(x, value = R8::arg(R8::type_character(pattern = "^[a-z]*$"))),
  description = "Another label. The impl for `Band` and every struct that extends it keeps the type."
)

#' contents
#'
#' What the fields of a panel hold.
#'
#' The generic `pkgr::contents`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @return The result of the method: character.
#' @export
contents <- R8::generic(
  "contents",
  R8::params(x),
  description = "What the fields of a panel hold.",
  return_type = R8::type_character()
)

#' moved
#'
#' The panel with its range moved, which keeps the type of the range.
#'
#' The generic `pkgr::moved`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param lo The lower end.
#' @param hi The upper end.
#' @return The result of the method: pkgr::Panel.
#' @export
moved <- R8::generic(
  "moved",
  R8::params(
    x,
    lo = R8::arg(R8::type_double()),
    hi = R8::arg(R8::type_double())
  ),
  description = "The panel with its range moved, which keeps the type of the range.",
  return_type = Panel
)

#' banded
#'
#' The panel over a new band, and of a new square.
#'
#' The generic `pkgr::banded`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param label The parameter `label`.
#' @return The result of the method: pkgr::Panel.
#' @export
banded <- R8::generic(
  "banded",
  R8::params(x, label = R8::arg(R8::type_character())),
  description = "The panel over a new band, and of a new square.",
  return_type = Panel
)

#' held
#'
#' The value of the range.
#'
#' The generic `pkgr::held`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @return The result of the method: subtype of pkgr::Interval.
#' @export
held <- R8::generic(
  "held",
  R8::params(x),
  description = "The value of the range.",
  return_type = R8::type_subtype(Interval)
)

#' refit
#'
#' The panel with other values of its open fields, where they are given.
#'
#' The generic `pkgr::refit`, declared in Rust.
#'
#' @param x A value, whose type selects the method.
#' @param range The range.
#' @param figure The figure.
#' @param frame The frame.
#' @param weights Weights, whose sum is added to the upper end of the frame.
#' @return The result of the method: pkgr::Panel.
#' @export
refit <- R8::generic(
  "refit",
  R8::params(
    x,
    range = R8::arg(R8::type_subtype(Interval)),
    figure = R8::arg(R8::type_dyn(Figure)),
    frame = R8::arg(R8::optional(Interval), NULL),
    weights = R8::arg(
      R8::optional(R8::type_vec(R8::type_double(min = 0))),
      NULL
    )
  ),
  description = "The panel with other values of its open fields, where they are given.",
  return_type = Panel
)
