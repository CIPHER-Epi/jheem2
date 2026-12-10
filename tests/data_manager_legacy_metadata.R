# Loading a data manager saved before metadata records existed builds the records from its url and details.
#   Rscript tests/data_manager_legacy_metadata.R     (with jheem2 installed)
# JHEEM2_TEST_LIBRARY, if set, is a library to load jheem2 from first.
library.path = Sys.getenv("JHEEM2_TEST_LIBRARY", unset = "")
if (nzchar(library.path)) .libPaths(c(library.path, .libPaths()))
suppressPackageStartupMessages(library(jheem2))

directory = tempfile("jheem2-legacy-metadata-")
dir.create(directory)
private.of = function(data.manager) data.manager$.__enclos_env__$private

#-- A manager written with put(): two outcomes, two sources, three stratifications, several (url, details)
#   pairs per stratification, pairs shared between stratifications, multi-valued url and details, and
#   points without data --#
dm = create.data.manager("legacy.test", description = "A test manager")
dm$register.parent.source(parent.source = "PARENT", full.name = "A parent source", short.name = "Parent")
dm$register.source(source = "source.a", parent.source = "PARENT", full.name = "Source A", short.name = "A")
dm$register.source(source = "source.b", parent.source = "PARENT", full.name = "Source B", short.name = "B")
dm$register.ontology("test.ont", ontology(year = as.character(2000:2005), location = c("MD", "VA", "PA"),
                                          age = c("young", "old"), incomplete.dimensions = c("year", "location")))
outcome.metadata = function(name) create.outcome.metadata(display.name = name, description = name,
                                                          scale = "non.negative.number", axis.name = name,
                                                          units = "people", singular.unit = "person")
dm$register.outcome("cases", metadata = outcome.metadata("Cases"))
dm$register.outcome("tests", metadata = outcome.metadata("Tests"))

put.block = function(outcome, source, years, locations, url, details, ages = NULL, value = 1)
{
    dimnames = list(year = years, location = locations)
    if (!is.null(ages)) dimnames$age = ages
    data = array(value + seq_len(prod(sapply(dimnames, length))), sapply(dimnames, length), dimnames)
    dm$put(data = data, outcome = outcome, metric = "estimate", source = source, ontology.name = "test.ont",
           url = url, details = details)
}
put.block("cases", "source.a", c("2000", "2001"), c("MD", "VA"), url = "u1", details = "d1")
put.block("cases", "source.a", c("2002", "2003"), c("MD", "VA"), url = c("u2", "u3"), details = "d1")
put.block("cases", "source.a", c("2004"), c("PA"), url = "u1", details = c("d2", "d3"))
put.block("cases", "source.a", c("2000", "2001"), c("MD", "VA", "PA"), url = "u4", details = "d2",
          ages = c("young", "old"))
put.block("tests", "source.b", c("2001", "2002"), c("VA"), url = "u2", details = "d1")   # new: "u2" is not "u2__u3"
put.block("tests", "source.b", c("2003", "2005"), c("PA"), url = "u5", details = "d4")
# new, and met after the two pairs above although its url and details come first in their lists
put.block("tests", "source.b", c("2004"), c("PA"), url = "u4", details = "d1")
put.block("tests", "source.b", c("2001"), c("MD"), url = "u1", details = "d1")           # met before, in 'cases'

save.manager = function(data.manager, name)
{
    file = file.path(directory, name)
    saved = data.manager
    save(saved, file = file)
    file
}
# A manager from before metadata records: the same object, without its records
save.legacy = function(data.manager, name, edit = NULL)
{
    copy = copy.data.manager(data.manager, name = data.manager$name, description = data.manager$description)
    private = private.of(copy)    # an environment, so assignments below change the copy
    private$i.metadata = NULL
    if (!is.null(edit)) edit(private)
    stopifnot(is.null(copy$metadata))
    save.manager(copy, name)
}
each.stratification = function(data.manager, fn)
{
    for (outcome in names(data.manager$data)) for (metric in names(data.manager$data[[outcome]]))
        for (source in names(data.manager$data[[outcome]][[metric]]))
            for (ont in names(data.manager$data[[outcome]][[metric]][[source]]))
                for (strat in names(data.manager$data[[outcome]][[metric]][[source]][[ont]]))
                    fn(c(outcome, metric, source, ont, strat))
}
at = function(x, path) x[[path[1]]][[path[2]]][[path[3]]][[path[4]]][[path[5]]]
record.text = function(data.manager, id)
    if (is.na(id)) NA_character_ else paste(sapply(data.manager$metadata.records[[id]], paste, collapse = ","), collapse = " / ")

#-- The records built on load describe every point exactly as the records written by put() did --#
legacy.file = save.legacy(dm, "legacy.rdata")
loaded = load.data.manager(legacy.file)
stopifnot(!is.null(loaded$metadata), identical(loaded$data, dm$data), identical(loaded$url, dm$url),
          identical(loaded$details, dm$details), identical(loaded$metadata.fields, dm$metadata.fields),
          setequal(loaded$metadata.keys, dm$metadata.keys), !anyDuplicated(loaded$metadata.keys))
first.met = integer(0)
each.stratification(loaded, function(path) {
    data = at(loaded$data, path)
    url = at(loaded$url, path)
    details = at(loaded$details, path)
    ids = at(loaded$metadata, path)
    # same shape and storage as the data; NaN where a point has no url or details
    stopifnot(identical(dim(ids), dim(data)), identical(dimnames(ids), dimnames(data)), is.double(ids),
              identical(is.na(ids), is.na(url) | is.na(details)), all(is.nan(ids[is.na(ids)])))
    stopifnot(identical(vapply(ids, record.text, character(1), data.manager = loaded),
                        vapply(at(dm$metadata, path), record.text, character(1), data.manager = dm)))
    first.met <<- c(first.met, ids[!is.na(ids)])
})
# records are numbered in the order their (url, details) pair is first met: by stratification, then by point
stopifnot(identical(as.integer(unique(first.met)), seq_along(loaded$metadata.records)), length(loaded$metadata.records) == 7)

#-- A pull resolves the same url and details from either set of records --#
pull.both = function(data.manager)
    data.manager$pull(outcome = "cases", metric = "estimate", source = "source.a", keep.dimensions = c("year", "location"),
                      append.attributes = c("url", "details"))
stopifnot(identical(pull.both(loaded), pull.both(dm)))

#-- Ids stored as integers give the same records as ids stored as doubles --#
integer.file = save.legacy(dm, "legacy-integer.rdata", edit = function(private) {
    ids = private$i.url$cases$estimate$source.a$test.ont$`year__location`
    storage.mode(ids) = "integer"
    private$i.url$cases$estimate$source.a$test.ont$`year__location` = ids
    ids = private$i.details$cases$estimate$source.a$test.ont$`year__location`
    storage.mode(ids) = "integer"
    private$i.details$cases$estimate$source.a$test.ont$`year__location` = ids
})
integer.ids = load.data.manager(integer.file)
stopifnot(is.integer(integer.ids$url$cases$estimate$source.a$test.ont$`year__location`),
          identical(integer.ids$metadata, loaded$metadata), identical(integer.ids$metadata.keys, loaded$metadata.keys))

#-- Ids that are not positions in the url and details lists are handled as before, alongside ordinary ids --#
odd.file = save.legacy(dm, "legacy-odd.rdata", edit = function(private) {
    ids = private$i.url$tests$estimate$source.b$test.ont$`year__location`
    ids[!is.na(ids)][1] = ids[!is.na(ids)][1] + 0.5      # read as its integer part, as before
    private$i.url$tests$estimate$source.b$test.ont$`year__location` = ids
})
odd = load.data.manager(odd.file)
stopifnot(identical(odd$metadata$cases, loaded$metadata$cases), identical(odd$metadata.keys, loaded$metadata.keys),
          identical(odd$metadata$tests, loaded$metadata$tests))

#-- A stratification whose url or details are not numeric ids gets no records, with a warning, as before --#
unrecognized.file = save.legacy(dm, "legacy-unrecognized.rdata", edit = function(private) {
    ids = private$i.url$tests$estimate$source.b$test.ont$`year__location`
    private$i.url$tests$estimate$source.b$test.ont$`year__location` = array(as.character(ids), dim(ids), dimnames(ids))
})
warning.message = NULL
unrecognized = withCallingHandlers(load.data.manager(unrecognized.file), warning = function(w) {
    warning.message <<- conditionMessage(w)
    invokeRestart("muffleWarning")
})
ids = unrecognized$metadata$tests$estimate$source.b$test.ont$`year__location`
stopifnot(grepl("1 stratification had url or details in an unrecognized format", warning.message),
          all(is.nan(ids)), identical(unrecognized$metadata$cases, loaded$metadata$cases))

#-- A manager saved with its records keeps them as they are --#
current = load.data.manager(save.manager(dm, "current.rdata"))
stopifnot(identical(current$metadata, dm$metadata), identical(current$metadata.records, dm$metadata.records),
          identical(current$metadata.keys, dm$metadata.keys))

unlink(directory, recursive = TRUE)
cat("Legacy data-manager metadata tests passed\n")
