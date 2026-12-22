# test-141-generate.R
# ::R8::
# 2026- EDG rtemis.org

# The R declarations that R8 writes for types declared in Rust.
#
# The generator of R/r8-types.R renders IR as R declaration calls. Each test
# declares types in R, renders their IR, declares the rendering again in the
# same namespace, and compares the IR: the round trip from IR to R to IR.

# The JSON text of the IR document of the declarations `types` and `traits`,
# each its IR, in the namespace `ns`, which `r8_ir_same()` reads.
ir_document <- function(ns, types = list(), traits = list()) {
  R8:::r8_ir_json(list(
    `$ir` = 1L,
    namespace = ns,
    types = unname(types),
    traits = unname(traits)
  ))
}

# Renders the declarations of `types` (in order) from their IR, declares the
# rendering in `ns`, with the objects of `traits`, by name, in reach, and
# returns whether the IR after reads to the same declarations as the IR before
# (`r8_ir_same()`), with the rendered lines.
round_trip <- function(ns, types, traits = list()) {
  before <- lapply(types, R8:::type_ir)
  lines <- unlist(lapply(before, function(ir) {
    if (ir[["kind"]] == "struct") {
      R8:::render_struct(ir, ns, rust_stored = FALSE)
    } else {
      R8:::render_enum(ir, ns)
    }
  }))
  text <- unlist(strsplit(lines, "\n", fixed = TRUE))
  env <- list2env(traits, parent = globalenv())
  op <- options(r8.namespace = ns)
  on.exit(options(op))
  eval(parse(text = text, keep.source = FALSE), envir = env)
  after <- lapply(before, function(ir) R8:::type_ir(env[[ir[["name"]]]]))
  list(
    same = R8:::r8_ir_same(ir_document(ns, before), ir_document(ns, after)),
    text = text
  )
}

test_that("every field type renders as R that declares the same IR", {
  types <- declare_in("gen_types", {
    P <- new_struct("P", fields = list(x = type_double(), y = type_double()))
    K <- new_enum(
      "K",
      variants = list(
        Linear = variant(description = "No kernel parameters."),
        Rbf = variant(fields = list(gamma = type_double(exclusive_min = 0))),
        Wrap = variant(of = P)
      ),
      tag = "kind",
      version = 2L
    )
    S <- new_struct(
      "S",
      fields = list(
        l = type_logical(),
        i = type_integer(min = -1L, max = 10L),
        ie = type_integer(min = -2L, max = 11L, whole_doubles = TRUE),
        iv = type_integer(values = c(1L, 2L, 3L)),
        d = type_double(exclusive_min = 0, infinite = TRUE, nan = TRUE),
        dv = type_double(values = c(0.5, 1.25)),
        ch = type_character(pattern = "^[a-z]+$"),
        cv = type_character(values = c("a", "b")),
        raw = type_raw(),
        date = type_date(),
        time = type_posixct(),
        time_zone = type_posixct(zone = "Asia/Tokyo"),
        time_open = type_posixct_open(),
        f = type_factor(levels = c("lo", "hi"), ordered = TRUE),
        f_open = type_factor_open(ordered = TRUE),
        js = type_semi_structured(),
        r = type_option(host_class("lm")),
        v = type_vec(
          type_double(min = 0),
          min_length = 1L,
          max_length = 5L,
          unique = TRUE
        ),
        o = type_option(type_integer()),
        o_context = field(type_option(type_double()), context = TRUE),
        o_computed = field(type_option(type_double()), compute = calc(d * 2)),
        h = type_btree_map(
          type_double(),
          keys = type_character(pattern = "^k")
        ),
        om = type_index_map(type_character()),
        p = P,
        k = K,
        m = type_matrix(
          type = type_option(type_double()),
          nrow = 2L,
          ncol = 3L
        ),
        mp = type_matrix(of = P),
        a = type_array(type = type_integer(), dim = c(2L, 3L, 4L)),
        sm = type_sparse_matrix(type = type_logical(), nrow = 4L),
        tb = type_table(
          columns = list(
            start = type_integer(),
            width = column(type_integer(min = 0L), unique = TRUE),
            label = column(type_character(), required = FALSE)
          ),
          open = TRUE,
          rules = list(rule(
            start + width <= 100L,
            description = "The end fits.",
            id = "END_FITS"
          ))
        ),
        tp = type_table(of = P)
      ),
      description = "Every field type."
    )
    list(P, K, S)
  })
  rt <- round_trip("gen_types", types)
  expect_true(
    rt[["same"]],
    info = paste(rt[["text"]], collapse = "\n")
  )
})

test_that("a struct that extends another renders with its own members", {
  types <- declare_in("gen_extends", {
    Range <- new_struct(
      "Range",
      fields = list(
        lo = field(type_double(), description = "The lower end."),
        hi = field(type_double(), default = 10),
        unit = type_option(type_character())
      ),
      rules = list(rule(lo <= hi, id = "ordered"))
    )
    Window <- new_struct(
      "Window",
      fields = list(label = type_character()),
      rules = list(rule(label != "", id = "labeled")),
      extends = Range,
      defaults = list(lo = 0, unit = "s")
    )
    Pane <- new_struct(
      "Pane",
      fields = list(
        within = type_subtype(Range),
        around = type_option(type_vec(type_subtype(Window)))
      ),
      extends = Window,
      defaults = list(unit = NULL)
    )
    Plain <- new_struct("Plain", extends = Range)
    list(Range, Window, Pane, Plain)
  })
  rt <- round_trip("gen_extends", types)
  expect_true(
    rt[["same"]],
    info = paste(rt[["text"]], collapse = "\n")
  )
  text <- paste(rt[["text"]], collapse = "\n")
  expect_match(text, "extends = Range,\n  defaults = list(lo = 0", fixed = TRUE)
  expect_match(text, "defaults = list(unit = NULL)", fixed = TRUE)
  expect_match(text, "R8::type_subtype(Range)", fixed = TRUE)
  # The roxygen block documents the inherited arguments of the constructor.
  expect_match(text, "#' @param lo The lower end.\n#' @param hi", fixed = TRUE)
  # A type is declared after its parent and the structs whose subtypes it
  # holds.
  irs <- lapply(types, R8:::type_ir)
  order <- vapply(
    R8:::type_order(rev(irs), "gen_extends"),
    function(t) t[["name"]],
    ""
  )
  expect_identical(order, c("Range", "Plain", "Window", "Pane"))
})

test_that("a field of any implementor of a trait renders as type_dyn()", {
  ns <- declare_in("gen_dyn", {
    Figure <- new_trait(
      "Figure",
      methods = list(area = trait_method(params(x)))
    )
    width <- generic("width", params(x))
    Panel <- new_struct(
      "Panel",
      fields = list(
        figure = type_dyn(Figure),
        wide = type_option(type_dyn(width)),
        all = type_vec(type_dyn(Figure), min_length = 1L)
      )
    )
    Frame <- new_enum(
      "Frame",
      variants = list(Of = variant(fields = list(figure = type_dyn(Figure))))
    )
    list(types = list(Panel, Frame), traits = list(Figure, width))
  })
  traits <- stats::setNames(ns[["traits"]], c("Figure", "width"))
  rt <- round_trip("gen_dyn", ns[["types"]], traits)
  expect_true(rt[["same"]])
  text <- paste(rt[["text"]], collapse = "\n")
  expect_match(text, "R8::type_dyn(Figure)", fixed = TRUE)
  expect_match(text, "R8::type_option(R8::type_dyn(width))", fixed = TRUE)
  irs <- lapply(ns[["types"]], R8:::type_ir)
  expect_setequal(
    R8:::dyn_traits(irs),
    c("gen_dyn::Figure", "gen_dyn::width")
  )
  # A trait of another namespace is found among the imported packages.
  expect_error(
    R8:::render_type(
      list(kind = "dyn", trait = "elsewhere::Figure"),
      "gen_dyn"
    ),
    class = "r8_error_namespace_not_imported"
  )
})

test_that("a trait and a generic render as R that declares the same IR", {
  traits <- declare_in("gen_traits", {
    P <- new_struct("P", fields = list(a = type_double()), version = 1L)
    Figure <- new_trait(
      "Figure",
      methods = list(
        area = trait_method(
          params(x),
          description = "The area.",
          return_type = type_double(min = 0)
        ),
        scaled = trait_method(
          params(x, by = arg(type_double(min = 0), 1), "..."),
          return_type = "Self"
        )
      ),
      description = "A figure.",
      tag = "kind",
      required_fields = list(
        name = type_character(),
        size = field(type_option(type_integer()), description = "The size.")
      )
    )
    tune <- generic(
      "tune",
      params(
        object,
        p = arg(P),
        any,
        n = arg(type_integer(), 10L),
        q = arg(type_option(P), NULL),
        r = arg(type_option(type_double())),
        s = arg(type_option(type_character()), "a"),
        v = arg(type_vec(type_double(), min_length = 1L), c(1, 2)),
        w = arg(type_date()),
        f = arg(type_dyn(Figure)),
        g = arg(type_subtype(P)),
        flag = arg(type_logical(), TRUE)
      ),
      description = "Tunes a model.",
      return_type = type_subtype(P)
    )
    near <- generic("near", params(x, y, by), dispatch = c("x", "y"))
    fit <- generic("fit", params(x, "*", n = arg(type_integer(), 1L)))
    pick <- generic("pick", params(x, k, "...", by = arg(type_character())))
    `size<-` <- generic(
      "size<-",
      params(x, value = arg(type_integer(min = 1L)))
    )
    list(
      objects = list(P = P),
      names = c("Figure", "tune", "near", "with_size", "fit", "pick")
    )
  })
  ir_of <- function(n) R8:::r8_trait_ir(paste0("gen_traits::", n))
  before <- lapply(traits[["names"]], ir_of)
  text <- unlist(lapply(before, R8:::render_trait, ns = "gen_traits"))
  text <- unlist(strsplit(text, "\n", fixed = TRUE))
  env <- list2env(traits[["objects"]], parent = globalenv())
  op <- options(r8.namespace = "gen_traits")
  on.exit(options(op))
  eval(parse(text = text, keep.source = FALSE), envir = env)
  after <- lapply(traits[["names"]], ir_of)
  expect_true(
    R8:::r8_ir_same(
      ir_document("gen_traits", traits = before),
      ir_document("gen_traits", traits = after)
    ),
    info = paste(text, collapse = "\n")
  )
  code <- paste(text, collapse = "\n")
  for (part in c(
    "p = R8::arg(P), any, n = R8::arg(R8::type_integer(), 10L)",
    "q = R8::arg(R8::type_option(P), NULL), r = R8::arg(R8::type_option(R8::type_double()))",
    "s = R8::arg(R8::type_option(R8::type_character()), \"a\")",
    "v = R8::arg(R8::type_vec(R8::type_double(), min_length = 1L), c(1, 2))",
    "w = R8::arg(R8::type_date()), f = R8::arg(R8::type_dyn(Figure))",
    "scaled = R8::trait_method(R8::params(x, by = R8::arg(R8::type_double(min = 0), 1), \"...\"), return_type = \"Self\")",
    "dispatch = c(\"x\", \"y\")",
    "R8::params(x, \"*\", n = R8::arg(R8::type_integer(), 1L))",
    "#' @param ... Must be empty. Marks the end of the positional parameters:",
    "R8::params(x, k, \"...\", by = R8::arg(R8::type_character()))",
    "`size<-` <- R8::generic(",
    "area <- Figure@area",
    "#' @return A value of the type of `x`."
  )) {
    expect_match(code, part, fixed = TRUE)
  }
  # A declaration follows those it names.
  types <- list(R8:::type_ir(traits[["objects"]][["P"]]))
  order <- vapply(
    R8:::type_order(c(rev(before), types), "gen_traits"),
    function(t) t[["name"]],
    ""
  )
  expect_lt(match("P", order), match("tune", order))
  expect_lt(match("Figure", order), match("tune", order))
})

test_that("a change to an inherited field without an R form is refused", {
  ir <- declare_in("gen_changed", {
    Range <- new_struct("Range", fields = list(lo = type_double()))
    Window <- new_struct("Window", extends = Range)
    R8:::type_ir(Window)
  })
  ir[["fields"]][[1L]][["sensitive"]] <- TRUE
  ir[["fields"]][[1L]][["description"]] <- "The lower end."
  expect_error(
    R8:::render_struct(ir, "gen_changed", rust_stored = FALSE),
    class = "r8_error_inherited_field_changed"
  )
})

test_that("a declaration read back from the registry as R lists declares the same type", {
  types <- declare_in("ir_lists", {
    K <- new_enum(
      "K",
      variants = list(
        Linear = variant(),
        Rbf = variant(
          fields = list(gamma = type_double(exclusive_min = 0, max = 10))
        )
      ),
      tag = "kind"
    )
    S <- new_struct(
      "S",
      fields = list(
        i = type_integer(min = 1L, max = 8L),
        f = type_factor(levels = c("lo", "hi"), ordered = TRUE),
        v = type_vec(type_double(min = 0), min_length = 1L, unique = TRUE),
        o = type_option(type_character(pattern = "^[a-z]+$")),
        h = type_btree_map(type_integer()),
        k = field(K, default = K@Linear, description = "A kernel."),
        tb = type_table(
          columns = list(
            start = type_integer(),
            label = column(type_character(), required = FALSE)
          )
        )
      ),
      rules = list(rule(
        i < 5L,
        when = !is.null(o),
        description = "i is small.",
        id = "I_SMALL"
      ))
    )
    list(K, S)
  })
  for (t in types) {
    before <- r8to_json(t)
    ir <- R8:::type_ir(t)
    expect_null(
      R8:::r8_declare_type(ir, "ir_lists", paste0("ir_lists::", ir[["name"]]))
    )
    expect_identical(r8to_json(t), before)
  }
})

test_that("field facts, defaults, and rules render as R that declares the same IR", {
  types <- declare_in("gen_facts", {
    K <- new_enum("K", variants = list(Linear = variant(), Poly = variant()))
    P <- new_struct("P", fields = list(x = type_double(), y = type_double()))
    S <- new_struct(
      "S",
      fields = list(
        cost = field(
          type_double(exclusive_min = 0),
          default = 1.5,
          description = "Cost; 100% is the maximum.",
          unit = "mg",
          sensitive = TRUE
        ),
        n = field(type_integer(), default = 2L),
        name = field(type_character(), default = "a \"b\""),
        w = field(type_vec(type_double()), default = c(0.1, 1 / 3)),
        k = field(K, default = K@Poly),
        origin = field(P, default = json_ir('{"x": 0, "y": 0}')),
        meta = field(type_semi_structured(), default = list(n = 1L, w = 0.5)),
        tags = field(
          type_option(type_vec(type_character())),
          extensions = list("rtemis:tunable" = TRUE, "rtemis:levels" = 3L)
        )
      ),
      rules = list(
        rule(
          cost <= 100 && cost > 0,
          description = "cost is in (0, 100].",
          id = "COST_MAX"
        ),
        rule(
          n >= 2L,
          when = is_variant(k, "Poly"),
          description = "Poly takes n >= 2.",
          id = "POLY"
        ),
        rule(
          !is.null(name) || name %in% c("a", "b"),
          description = "name is set.",
          id = "NAME"
        ),
        rule(
          json_ir(
            '{"and": [{">": [{"val": ["n"]}, 0]}, {"<": [{"val": ["n"]}, 9]}, {"!==": [{"val": ["name"]}, ""]}]}'
          ),
          description = "Three conditions.",
          id = "ALL"
        )
      )
    )
    list(K, P, S)
  })
  rt <- round_trip("gen_facts", types)
  expect_true(
    rt[["same"]],
    info = paste(rt[["text"]], collapse = "\n")
  )
  text <- paste(rt[["text"]], collapse = "\n")
  # R forms where R has one; json_ir() for a default where it does not.
  expect_match(text, "default = K@Poly", fixed = TRUE)
  expect_match(text, "cost <= 100 && cost > 0", fixed = TRUE)
  expect_match(text, "when = is_variant(k, \"Poly\")", fixed = TRUE)
  expect_match(
    text,
    "default = R8::json_ir('{\"x\":0,\"y\":0}')",
    fixed = TRUE
  )
  expect_match(text, "`&&`(n > 0, n < 9, name != \"\")", fixed = TRUE)
  expect_match(
    text,
    "default = R8::json_ir('{\"n\":{\"$integer\":1},\"w\":0.5}')",
    fixed = TRUE
  )
  expect_match(text, "100\\% is the maximum", fixed = TRUE)
})

test_that("a rule renders in R's notation, each branch of an if in braces, and reads back", {
  # The text that the generator writes for the expression of `json`, after
  # the check that rule() reads it back to the same expression.
  r <- function(json) {
    x <- R8:::r8_logic(call("json_ir", json))
    text <- R8:::render_logic(x)
    expect_identical(R8:::r8_logic(str2lang(text)), x, info = text)
    text
  }
  expect_identical(r('{"<=": [{"val": ["a", "b"]}, 1.5]}'), "a$b <= 1.5")
  expect_identical(
    r(
      '{"if": [{"is_null": [{"val": ["a"]}]}, true, {">": [{"val": ["a"]}, 2]}]}'
    ),
    "if (is.null(a)) { TRUE } else { a > 2 }"
  )
  # `else if` is the flat form; an `if` in a branch is the nested form.
  expect_identical(
    r('{"if": [{"val": ["a"]}, 1, {"val": ["b"]}, 2, 3]}'),
    "if (a) { 1 } else if (b) { 2 } else { 3 }"
  )
  expect_identical(
    r('{"if": [{"val": ["a"]}, 1, {"if": [{"val": ["b"]}, 2, 3]}]}'),
    "if (a) { 1 } else { if (b) { 2 } else { 3 } }"
  )
  expect_identical(
    r('{"if": [{"val": ["a"]}, {"if": [{"val": ["b"]}, 2, 3]}, 4]}'),
    "if (a) { if (b) { 2 } else { 3 } } else { 4 }"
  )
  expect_identical(
    r('{">": [{"+": [1, {"if": [{"val": ["a"]}, 2, 3]}]}, 4]}'),
    "1 + (if (a) { 2 } else { 3 }) > 4"
  )
  expect_identical(r('{"*": [{"+": [{"val": ["a"]}, 1]}, 2]}'), "(a + 1) * 2")
  # R8's JSON form: `{"$integer": n}` is an integer.
  expect_identical(
    r('{"*": [{"+": [{"val": ["a"]}, {"$integer": 1}]}, 2]}'),
    "(a + 1L) * 2"
  )
  expect_identical(
    r('{"in": [{"val": ["k"]}, ["x", "y"]]}'),
    "k %in% c(\"x\", \"y\")"
  )
  # Three operands of `and` take a function's spelling.
  expect_identical(
    r('{"and": [{"<": [{"val": ["n"]}, {"$integer": 3}]}, true, false]}'),
    "`&&`(n < 3L, TRUE, FALSE)"
  )
})

test_that("json_ir() carries JSON into the IR as written", {
  r <- rule(
    json_ir('{"and": [{">": [{"val": ["a"]}, 0.5]}, true, false]}'),
    description = "m",
    id = "AND3"
  )
  expect_identical(
    R8:::r8_ir_json(unclass(r)),
    '{"id":"AND3","invariant":{"and":[{">":[{"val":["a"]},0.5]},true,false]},"description":"m"}'
  )
  expect_error(json_ir("{not json"), class = "r8_error_json_ir_not_json")
  expect_error(json_ir(c("1", "2")), class = "r8_error_json_ir_text_invalid")
  expect_output(print(json_ir("[1, 2]")), "<r8 json_ir> [1, 2]", fixed = TRUE)
})

test_that("a Rust-stored type constructs values once its codec is registered", {
  S <- declare_in("gen_rust", {
    new_struct("S", fields = list(x = type_double()), storage = "rust")
  })
  expect_identical(attr(S, "r8_storage"), "rust")
  expect_error(S(x = 1), class = "r8_error_codec_missing")
  expect_error(r8from_json(S, '{"x": 1}'), class = "r8_error_codec_missing")
})

test_that("registration lists every difference between R declarations and the exports", {
  compared <- list(
    type_name = c("p::A", "p::B", "p::C", "p::D"),
    status = c("missing", "differs", "same", "same"),
    codec = c(TRUE, FALSE, TRUE, FALSE)
  )
  err <- expect_error(
    R8:::check_exports("p", compared, rust_stored = c("p::D")),
    class = "r8_error_declarations_differ_exports"
  )
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "`p::A` is declared in the compiled exports and has no R declaration.",
    fixed = TRUE
  )
  expect_match(msg, "The R declaration of `p::B` differs", fixed = TRUE)
  expect_match(
    msg,
    "`p::C` has a codec in the compiled exports; its R declaration takes storage = \"rust\".",
    fixed = TRUE
  )
  expect_match(
    msg,
    "`p::D` is declared with storage = \"rust\"; the compiled exports carry no codec for it.",
    fixed = TRUE
  )
  expect_match(msg, "R8::r8document_rust()", fixed = TRUE)
  expect_null(R8:::check_exports(
    "p",
    list(type_name = "p::A", status = "same", codec = TRUE),
    rust_stored = "p::A"
  ))
  expect_error(
    R8:::check_exports("p", NULL, rust_stored = "p::A"),
    class = "r8_error_declarations_differ_exports"
  )
})

test_that("a Rust-stored enum's variants and unit values wait for its codec", {
  E <- declare_in("gen_rust_enum", {
    new_enum(
      "E",
      variants = list(
        A = variant(fields = list(x = type_double())),
        B = variant()
      ),
      storage = "rust"
    )
  })
  expect_identical(attr(E, "r8_storage"), "rust")
  expect_error(E@A(x = 1), class = "r8_error_codec_missing")
  expect_error(E@B, class = "r8_error_codec_missing")
  lines <- R8:::render_enum(
    R8:::type_ir(E),
    "gen_rust_enum",
    rust_stored = TRUE
  )
  expect_true("  storage = \"rust\"" %in% lines)
})

test_that("generated code compares by tokens, so formatting keeps it current", {
  a <- c(
    "# r8-types.R",
    "S <- R8::new_struct(\"S\", fields = list(x = R8::type_double()))"
  )
  b <- c(
    "# r8-types.R",
    "S <- R8::new_struct(",
    "  \"S\",",
    "  fields = list(x = R8::type_double())",
    ")"
  )
  expect_true(R8:::same_code(a, b))
  expect_false(R8:::same_code(a, sub("double", "integer", b)))
  expect_false(R8:::same_code(a, sub("r8-types.R", "other.R", b)))
  expect_false(R8:::same_code(character(), b))
  expect_false(R8:::same_code("S <- (", b))
})

test_that("an expression that R's rule text reads back to no rule has no source", {
  # `<` of three operands, which the text writes as the function of its key,
  # `` `<`(1, 2, 3) ``, and which every reader refuses.
  expect_error(
    R8:::render_logic(list("<" = list(1, 2, 3))),
    class = "r8_error_rule_not_writable"
  )
})

test_that("a default's source is the literal that its context reads back", {
  # The core writes the literal and R's reader of the context reads it back
  # to the same literal; a default without an R literal is refused.
  src <- function(form, type, context = "field") {
    R8:::unwrap(
      R8:::r8_default_source(form, type, context, NULL, "ns", "ns::S", "x")
    )
  }
  double <- list(kind = "double")
  for (context in c("field", "inherited", "parameter")) {
    expect_identical(src(1 / 3, double, context), "0x1.5555555555555p-2")
  }
  names <- list(kind = "vec", element = list(kind = "character"))
  expect_identical(src(list("a", "b"), names), "c(\"a\", \"b\")")
  expect_identical(
    src(NULL, list(kind = "option", inner = names), "parameter"),
    "NULL"
  )
  expect_error(
    src("AQ==", list(kind = "raw")),
    class = "r8_error_default_not_writable"
  )
})

test_that("R reads each number of the generator's corpus back to its double", {
  # Each row is a text of the core's `r_double()` and the bits of the double it
  # writes, as 16 hexadecimal digits: decimals of at most 15 digits whose
  # exponent lies within ±22, R's hexadecimal form of every other finite
  # double, the subnormals as `0x0.<digits>p-1022`, and `-0`. The core's
  # test `writes_doubles_that_read_back` checks the text of each of its own
  # cases. The test compares the bits of R's value as the same 16 digits,
  # which tell `-0` from `0`.
  # spec: R8/cleanup#the-r-source-that-the-core-writes
  corpus <- utils::read.delim(
    test_path("fixtures", "r-double.tsv"),
    colClasses = "character"
  )
  expect_gt(nrow(corpus), 100L)
  bits_of <- function(x) {
    paste(format(writeBin(x, raw(), endian = "big")), collapse = "")
  }
  for (i in seq_len(nrow(corpus))) {
    expect_identical(
      bits_of(eval(str2lang(corpus$text[[i]]), baseenv())),
      corpus$bits[[i]],
      info = corpus$text[[i]]
    )
  }
})
