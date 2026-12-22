# test-501-across.R
# ::R8::
# 2026- EDG rtemis.org

# A type of one package used in another, both current.
#
# These tests install two packages, one of which uses the types of the
# other: as the parent of a struct, the type of a field, the argument of a
# generic, and the first argument of a method.

scenario(
  "D1",
  "a struct extends a struct of another package, until that struct changes",
  situation = "Package pb declares a struct that extends a struct of pa. Later pa changes the parent, and pb is not installed again.",
  risk = "The child keeps the fields and rules of the earlier parent, and methods of pa meet a value of another shape.",
  result = "Methods of pa apply to the child. After the change, pb is refused when it loads, and asks to be installed again.",
  how = "installed",
  code = {
    lib <- install_test_packages()
    out <- run_r(
      lib,
      c(
        "suppressPackageStartupMessages({library(r8pkgA); library(r8pkgB)})",
        "x <- Panel(w = 3, h = 2, label = 'p')",
        "cat('class', paste(class(x), collapse = ','), '\\n')",
        "r <- tryCatch(Panel(w = 1, h = 2, label = 'p'), error = function(e) conditionMessage(e))",
        "cat('rule', grepl('WIDE', r), '\\n')",
        # pkga::Rect declared again with another field, as a reloaded r8pkgA
        # would: Panel is stale, and r8pkgA's load warns of it.
        "ir <- R8:::r8_type_ir('pkga::Rect')",
        "ir$fields <- c(ir$fields, list(list(name = 'd', type = list(kind = 'double'))))",
        "invisible(R8:::r8_declare_type(ir, 'pkga', 'pkga::Rect'))",
        "w <- tryCatch(R8:::stale_elsewhere('r8pkgA'), warning = function(w) w)",
        "cat('warning', inherits(w, 'r8_stale_warning'), grepl('pkgb::Panel', conditionMessage(w)), '\\n')",
        "e <- tryCatch(Panel(w = 3, h = 2, label = 'p'), error = function(e) conditionMessage(e))",
        "cat('stale', grepl('declare `pkgb::Panel` again', e, fixed = TRUE), '\\n')"
      )
    )
    info <- paste(out, collapse = "\n")
    expect_true("class pkgb::Panel,pkga::Rect,r8_value " %in% out, info = info)
    expect_true("rule TRUE " %in% out, info = info)
    expect_true("warning TRUE TRUE " %in% out, info = info)
    expect_true("stale TRUE " %in% out, info = info)
    # r8pkgB installed against an earlier r8pkgA is refused at load.
    src <- tempfile("r8pkgA2")
    dir.create(src)
    file.copy(test_path("packages", "r8pkgA"), src, recursive = TRUE)
    types <- file.path(src, "r8pkgA", "R", "types.R")
    writeLines(
      sub(
        "h = R8::type_double(min = 0),",
        "h = R8::type_double(min = 0),\n    d = R8::field(R8::type_double(), default = 0),",
        readLines(types),
        fixed = TRUE
      ),
      types
    )
    lib2 <- tempfile("r8lib2")
    dir.create(lib2)
    system2(
      file.path(R.home("bin"), "R"),
      c(
        "CMD",
        "INSTALL",
        "--no-test-load",
        paste0("--library=", lib2),
        file.path(src, "r8pkgA")
      ),
      stdout = TRUE,
      stderr = TRUE
    )
    out <- run_r(
      c(lib2, lib),
      c(
        "library(r8pkgA)",
        "r <- tryCatch(library(r8pkgB), error = function(e) conditionMessage(e))",
        "cat('refused', grepl('extends_stale', paste(r, collapse = ' ')), '\\n')"
      )
    )
    expect_true("refused TRUE " %in% out, info = paste(out, collapse = "\n"))
  }
)

scenario(
  "D2",
  "a type of one package is a field, an argument, and the owner of a method in another",
  situation = "Package pb has a struct with a field of a type of pa, a generic with an argument of the type, and a method of a generic of pa for its own struct.",
  risk = "A value that is not of the type goes into the field or the argument, or a call runs the method of the other package.",
  result = "The field and the argument take values of the type only, and a call runs the method of the type of its argument.",
  how = "installed",
  code = {
    first <- pa_first()
    out <- said(
      c(first$pb, first$pa),
      c(
        "library(pb)",
        "h <- Holder(p = pa::Point(x = 6, y = 2), label = 'a')",
        "say('field', c(h$p$x, R8::r8variant_name(h$kind)))",
        "say('argument', first(h, pa::Point(x = 1, y = 0)))",
        "say('method', c(pa::mag(h), pa::mag(h$p)))",
        "say('wrong field', Holder(p = h, label = 'a'))",
        "say('wrong argument', first(h, h))",
        "say('wrong call', pa::mag(3))"
      )
    )
    expect_said(
      out,
      field = "^6 A$",
      argument = "^7$",
      method = "^106 +6$",
      "wrong field" = "^error: .*`p`",
      "wrong argument" = "^error: .*`p`",
      "wrong call" = "^error: .*\\[method_missing\\]"
    )
  }
)

scenario(
  "D3",
  "one package converts the values of another",
  situation = "Package pc declares a type, and a conversion to it from a type of pa.",
  risk = "The conversion is not found, or runs for a value of another type.",
  result = "The conversion runs for values of pa's type, and any other value is an error.",
  how = "installed",
  code = {
    first <- pa_first()
    pc <- install_version(
      write_package(
        tempfile("src"),
        "pc",
        c(
          "Polar <- R8::new_struct('Polar', fields = list(r = R8::type_double(min = 0)))",
          "R8::impl(R8::From(pa::Point), target = Polar, methods = list(from = function(x) Polar(r = sqrt(x$x^2 + x$y^2))))"
        ),
        "Polar",
        imports = "pa"
      ),
      libs = first$pa
    )
    out <- said(
      c(pc, first$pa),
      c(
        "library(pc)",
        "say('convert', R8::r8convert(pa::Point(x = 3, y = 4), Polar)$r)",
        "say('from', Polar@from(pa::Point(x = 3, y = 4))$r)",
        "say('other', R8::r8convert(pa::Kind@A, Polar))"
      )
    )
    expect_said(out, convert = "^5$", from = "^5$", other = "^error: ")
  }
)

scenario(
  "D6",
  "two packages that use a third agree on its type",
  situation = "Packages pb and pc both use a type of pa, and a script passes values from one to the other.",
  risk = "Each has its own copy of the type, and refuses the values of the other.",
  result = "Both use the one type of pa, in either order of loading.",
  how = "installed",
  code = {
    first <- pa_first()
    pc <- install_version(
      write_package(
        tempfile("src"),
        "pc",
        c(
          "make <- function() pa::Point(x = 1, y = 2)",
          "Pair <- R8::new_struct('Pair', fields = list(a = pa::Point, b = pa::Point))"
        ),
        c("make", "Pair"),
        imports = "pa"
      ),
      libs = first$pa
    )
    libs <- c(pc, first$pb, first$pa)
    for (order in list(c("pb", "pc"), c("pc", "pb"))) {
      out <- said(
        libs,
        c(
          sprintf("library(%s)", order),
          "h <- Holder(p = make(), label = 'a')",
          "say('used', first(h, make()))",
          "say('pair', Pair(a = h$p, b = make())$b$y)"
        )
      )
      expect_said(out, used = "^2$", pair = "^2$")
    }
  }
)

scenario(
  "D7",
  "S4 classes of one name in two packages are two classes",
  situation = "Packages gps and audio each define an S4 class Track, and hike extends the Track of audio. Package pt declares methods, a conversion, and types for both.",
  risk = "The methods and fields of one class take the objects of the other, whose slots hold something else.",
  result = "Each object takes the methods, conversions, and fields of its own package's class, and an object of a class that extends one takes those of the class it extends.",
  how = "installed",
  code = {
    # A Dot of one shape in both packages, and a Track of another parent.
    track <- function(name, parent, more = character(), s4 = character()) {
      write_package(
        tempfile("src"),
        name,
        c(
          sprintf(
            "setClass('%s', representation('VIRTUAL'))",
            c("Shape", parent)
          ),
          "Dot <- setClass('Dot', contains = 'Shape', representation(n = 'numeric'))",
          sprintf(
            "Track <- setClass('Track', contains = '%s', representation(n = 'numeric'))",
            parent
          ),
          more
        ),
        c("Track", "Dot"),
        imports = "methods",
        s4 = c("Shape", "Dot", "Track", parent, s4)
      )
    }
    gps <- install_version(track("gps", "Path"))
    audio <- install_version(track(
      "audio",
      "Noise",
      "setClassUnion('Sound', c('Track', 'character'))",
      "Sound"
    ))
    hike <- install_version(
      write_package(
        tempfile("src"),
        "hike",
        "Trip <- setClass('Trip', contains = 'Track')",
        "Trip",
        imports = c("methods", "audio"),
        s4 = "Trip"
      ),
      libs = audio
    )
    pt <- install_version(
      write_package(
        tempfile("src"),
        "pt",
        c(
          "s4 <- function(class, package) R8::host_class(class, package = package, system = 's4')",
          "Gps <- s4('Track', 'gps')",
          "Audio <- s4('Track', 'audio')",
          "describe <- R8::generic('describe', R8::params(x))",
          "R8::implement(describe, Gps) <- function(x) 'gps'",
          "R8::implement(describe, Audio) <- function(x) 'audio'",
          "R8::implement(describe, s4('Trip', 'hike')) <- function(x) paste('trip and', R8::r8next_impl())",
          "sound <- R8::generic('sound', R8::params(x))",
          "R8::implement(sound, s4('Sound', 'audio')) <- function(x) 'sound'",
          "parent <- R8::generic('parent', R8::params(x))",
          "R8::implement(parent, s4('Path', 'gps')) <- function(x) 'path'",
          "R8::implement(parent, s4('Noise', 'audio')) <- function(x) 'noise'",
          "shape <- R8::generic('shape', R8::params(x))",
          "R8::implement(shape, s4('Shape', 'gps')) <- function(x) 'gps shape'",
          "both <- R8::generic('both', R8::params(x))",
          "R8::implement(both, s4('Shape', 'gps')) <- function(x) 'gps shape'",
          "R8::implement(both, s4('Shape', 'audio')) <- function(x) 'audio shape'",
          "Point <- R8::new_struct('Point', fields = list(from = R8::type_character()))",
          "as_point <- R8::r8converter(Point)",
          "R8::implement(as_point, Gps) <- function(x) Point(from = 'gps')",
          "R8::implement(as_point, Audio) <- function(x) Point(from = 'audio')",
          "Held <- R8::new_struct('Held', fields = list(t = R8::optional(Gps)))",
          "take <- R8::new_function('take', function(x = R8::arg(Audio)) 'taken')",
          "give <- R8::new_function('give', function(x) x, return_type = Audio)",
          "made <- R8::generic('made', R8::params(x, out), return_type = Gps)",
          "R8::implement(made, Point) <- function(x, out) out",
          "Turned <- R8::new_trait('Turned', methods = list(rev = R8::trait_method(R8::params(x))))",
          "R8::impl(Turned, target = Gps, methods = list(rev = function(x) 'gps turned'))",
          "R8::impl(Turned, target = Audio, methods = list(rev = function(x) 'audio turned'))"
        ),
        c(
          "describe",
          "sound",
          "parent",
          "shape",
          "both",
          "Point",
          "Held",
          "take",
          "give",
          "made"
        ),
        imports = c("gps", "audio", "hike")
      ),
      libs = c(gps, audio, hike)
    )
    for (order in list(c("gps", "audio"), c("audio", "gps"))) {
      out <- said(
        c(pt, hike, gps, audio),
        c(
          sprintf("loadNamespace('%s')", order),
          "library(pt)",
          "g <- gps::Track(n = 1)",
          "a <- audio::Track(n = 1)",
          "h <- hike::Trip(n = 1)",
          "s3 <- structure(list(), class = 'Track')",
          "say('dispatch', c(describe(g), describe(a), describe(h)))",
          "say('s3', describe(s3))",
          "say('union', c(sound(a), sound(h)))",
          "say('other union', sound(g))",
          "say('parents', c(parent(g), parent(a), parent(h)))",
          "say('shape', shape(gps::Dot(n = 1)))",
          "say('other shape', shape(audio::Dot(n = 1)))",
          "say('shapes', c(both(gps::Dot(n = 1)), both(audio::Dot(n = 1))))",
          "from <- function(x) R8::r8convert(x, Point)$from",
          "say('convert', c(from(g), from(a), from(h)))",
          "say('convert s3', from(s3))",
          "say('field', Held(t = g)$t@n)",
          "say('other field', Held(t = a))",
          "say('parameter', c(take(a), take(h)))",
          "say('other parameter', take(g))",
          "say('S3 parameter', take(s3))",
          "say('S3 result', give(s3))",
          "say('method result', made(Point(from = 'x'), g)@n)",
          "say('other method result', made(Point(from = 'x'), a))",
          "say('result', c(give(a)@n, give(h)@n))",
          "say('other result', give(g))",
          "say('S3 generic', c(rev(g), rev(a), rev(h)))"
        )
      )
      expect_said(
        out,
        dispatch = "^gps +audio +trip and audio$",
        s3 = "^error: ",
        union = "^sound sound$",
        `other union` = "^error: ",
        parents = "^path +noise +noise$",
        shape = "^gps shape$",
        `other shape` = "^error: ",
        shapes = "^gps shape +audio shape$",
        convert = "^gps +audio +audio$",
        `convert s3` = "^error: ",
        field = "^1$",
        `other field` = "^error: .*`gps`.*`audio`",
        parameter = "^taken taken$",
        `other parameter` = "^error: .*`audio`",
        `S3 parameter` = "^error: ",
        `S3 result` = "^error: ",
        `method result` = "^1$",
        `other method result` = "^error: .*`gps`",
        result = "^1 1$",
        `other result` = "^error: .*`audio`",
        `S3 generic` = "^gps turned +audio turned +audio turned$"
      )
    }
  }
)
