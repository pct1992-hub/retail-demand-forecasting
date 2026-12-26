# Writes the Power BI project in dashboard/ from the four export files. Open "Demand Forecast.pbip" in
# Power BI Desktop and press Refresh. Once pages are edited by hand in Power BI, don't rerun this:
# it replaces the project, so it stops unless M5_REBUILD=1.

library(jsonlite)
NAME <- "Demand Forecast"; ROOT <- Sys.getenv("M5_DASH_ROOT", "dashboard")
if (file.exists(file.path(ROOT, paste0(NAME, ".pbip"))) && Sys.getenv("M5_REBUILD") != "1") stop("dashboard/ exists. Set M5_REBUILD=1 to replace it.")
DATA <- paste0(gsub("/", "\\\\", normalizePath("data/processed/dashboard", winslash = "/")), "\\")
put <- function(text, ...) { f <- file.path(ROOT, ...); dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE); writeLines(enc2utf8(text), f, useBytes = TRUE) }
# Title case for every title, header and label: capitals except on short joining words, unless first or last
SMALL <- c("a", "an", "the", "and", "but", "or", "nor", "for", "of", "in", "on", "at", "to", "by", "as")
tc1 <- function(s) { w <- strsplit(s, " ", fixed = TRUE)[[1]]; keep <- tolower(w) %in% SMALL; keep[c(1, length(w))] <- FALSE
  w[!keep] <- gsub("(^|[(-])([a-z])", "\\1\\U\\2", w[!keep], perl = TRUE); paste(w, collapse = " ") }
tc <- function(s) vapply(s, tc1, "", USE.NAMES = FALSE)
put_json <- function(x, ...) put(toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA), ...)
SM <- paste0(NAME, ".SemanticModel"); RP <- paste0(NAME, ".Report"); SCHEMA <- "https://developer.microsoft.com/json-schemas/fabric/"

# ---------------------------------------------------------------- data model
# Category labels come from the export files in sentence case, so Power Query retitles them
relabel <- function(cols, values) sprintf("Table.TransformColumns(PREV, {%s})", paste0("{\"", cols, "\", each Record.FieldOrDefault([", paste0("#\"", values, "\" = \"", tc(values), "\"", collapse = ", "), "], _, _), type text}", collapse = ", "))
TESTS <- c("Clean test", "Seen during development"); SEGTYPES <- c("Volume group", "Variability group", "Long gaps left out")
SEGMENTS <- c("low", "medium", "high", "Y (variable)", "X (steady)", "Z (erratic)", "too new")
DRIVERS <- c("Stopped selling", "Price change", "Came back after a gap", "Trend before the start", "New item", "No visible cause")
q <- function(n) if (grepl("^[A-Za-z_][A-Za-z0-9_]*$", n)) n else paste0("'", n, "'")
column <- function(name, type, source, format = NULL, hidden = FALSE, sort = NULL)
  c(paste0("\tcolumn ", q(name)), paste0("\t\tdataType: ", type), if (hidden) "\t\tisHidden", if (!is.null(format)) paste0("\t\tformatString: ", format),
    "\t\tsummarizeBy: none", if (!is.null(sort)) paste0("\t\tsortByColumn: ", q(sort)), paste0("\t\tsourceColumn: ", source), "")
measure <- function(name, dax, format = "#,##0") c(paste0("\tmeasure ", q(name), " ="), paste0("\t\t\t", strsplit(dax, "\n")[[1]]), if (!is.null(format)) paste0("\t\tformatString: ", format), "")
table <- function(name, columns, m, measures = NULL) put(c(paste0("table ", q(name)), "", measures, columns, paste0("\tpartition ", q(name), " = m"), "\t\tmode: import", "\t\tsource =", paste0("\t\t\t\t", strsplit(m, "\n")[[1]]), ""),
                                                         SM, "definition/tables", paste0(name, ".tmdl"))
types <- c(string = "type text", double = "type number", int64 = "Int64.Type", dateTime = "type date", boolean = "type logical")
read_csv_m <- function(file, cols, extra = NULL) {   # cols: source name -> model type
  step <- "Typed"; lines <- c("let", sprintf('    Source = Csv.Document(File.Contents(DataFolder & "%s"), [Delimiter = ",", Encoding = 65001, QuoteStyle = QuoteStyle.Csv]),', file),
    "    Headers = Table.PromoteHeaders(Source, [PromoteAllScalars = true]),",
    sprintf('    Kept = Table.SelectColumns(Headers, {%s}),', paste0('"', names(cols), '"', collapse = ", ")),
    sprintf('    Typed = Table.TransformColumnTypes(Kept, {%s}, "en-US")', paste0('{"', names(cols), '", ', types[cols], "}", collapse = ", ")))
  for (e in names(extra)) { lines[length(lines)] <- paste0(lines[length(lines)], ","); lines <- c(lines, sprintf("    %s = %s", e, sub("PREV", step, extra[[e]]))); step <- e }
  paste(c(lines, "in", paste0("    ", step)), collapse = "\n")
}

put(c("database", "\tcompatibilityLevel: 1601", ""), SM, "definition/database.tmdl")
put(c("model Model", "\tculture: en-US", "\tdefaultPowerBIDataSourceVersion: powerBI_V3", "\tdiscourageImplicitMeasures", "\tmaxParallelismPerRefresh: 1", "\tsourceQueryCulture: en-US", "",
      "annotation __PBI_TimeIntelligenceEnabled = 0", "", paste("ref table", c("Items", "Tests", "Weeks", "Forecasts", "Ranges", "Exceptions", "Accuracy", "Show")), ""), SM, "definition/model.tmdl")
put(c("/// Folder that holds the four export files. Change this if the project moves.", paste0('expression DataFolder = "', DATA, '" meta [IsParameterQuery = true, Type = "Text", IsParameterQueryRequired = true]'), "",
      "\tannotation PBI_ResultType = Text", ""), SM, "definition/expressions.tmdl")
rel <- function(id, from, to) c(paste("relationship", id), paste0("\tfromColumn: ", from), paste0("\ttoColumn: ", to), "")
put(c(rel("forecasts_items", "Forecasts.item_store", "Items.item_store"), rel("exceptions_items", "Exceptions.item_store", "Items.item_store"), rel("forecasts_weeks", "Forecasts.week_start", "Weeks.Week"),
      rel("ranges_weeks", "Ranges.week_start", "Weeks.Week"), rel("weeks_tests", "Weeks.start_week", "Tests.start_week"), rel("exceptions_tests", "Exceptions.start_week", "Tests.start_week")), SM, "definition/relationships.tmdl")
put_json(list(version = "4.2", settings = setNames(list(), character())), SM, "definition.pbism")

item_cols <- c(item_store = "string", item_id = "string", store_id = "string", state_id = "string", dept_id = "string", volume_group = "string", variability_group = "string", intermittent = "boolean", had_long_gap = "boolean", weeks_of_history = "int64")
table("Items", c(column("item_store", "string", "item_store", hidden = TRUE), column("Item", "string", "item_id"), column("Store", "string", "store_id"), column("State", "string", "state_id"), column("Department", "string", "dept_id"),
                 column("Volume group", "string", "volume_group"), column("Variability group", "string", "variability_group"), column("Intermittent", "boolean", "intermittent"), column("Had a long gap", "boolean", "had_long_gap"),
                 column("Weeks of history", "int64", "weeks_of_history", "0")), read_csv_m("items.csv", item_cols, list(Titled = relabel(c("volume_group", "variability_group"), SEGMENTS))))
table("Tests", c(column("start_week", "dateTime", "start_week", "Short Date", TRUE), column("Test", "string", "Test", sort = "Order"), column("Test type", "string", "test_set"), column("Order", "int64", "Order", "0", TRUE)),
      read_csv_m("exceptions.csv", c(start_week = "dateTime", test_set = "string"), list(
        Distinct = "Table.Distinct(PREV)",
        Labeled = 'Table.AddColumn(PREV, "Test", each Date.ToText([start_week], "MMM d", "en-US") & " to " & Date.ToText(Date.AddDays([start_week], 83), "MMM d, yyyy", "en-US") & (if [test_set] = "Clean test" then " (Clean Test)" else " (Seen Earlier)"), type text)',
        Ordered = 'Table.AddColumn(PREV, "Order", each -Number.From([start_week]), Int64.Type)', Titled = relabel("test_set", TESTS))))
table("Weeks", c(column("Week", "dateTime", "week_start", "mmm d, yyyy"), column("start_week", "dateTime", "start_week", "Short Date", TRUE), column("Weeks ahead", "int64", "weeks_ahead", "0")),
      read_csv_m("forecasts.csv", c(week_start = "dateTime", start_week = "dateTime", weeks_ahead = "int64"), list(Distinct = "Table.Distinct(PREV)")))
num <- function(names) unlist(lapply(names, \(n) column(n, "double", n, "#,##0.0", TRUE)))
f_cols <- c(week_start = "dateTime", level = "string", item_store = "string", model = "string", forecast_units = "double", lower_units = "double", upper_units = "double", actual_units = "double", forecast_dollars = "double", actual_dollars = "double", price = "double")
model_dax <- function(m) sprintf('CALCULATE(IF([Dollars picked], SUM(Forecasts[forecast_dollars]), SUM(Forecasts[forecast_units])), Forecasts[model] = "%s")', m)
range_dax <- function(b) sprintf('VAR OneItem = HASONEVALUE(Items[Item])
VAR OneStore = HASONEVALUE(Items[Store])
VAR OneDept = HASONEVALUE(Items[Department])
VAR EveryStore = COUNTROWS(VALUES(Items[Store])) = CALCULATE(DISTINCTCOUNT(Items[Store]), ALL(Items))
VAR DeptPicked = SELECTEDVALUE(Items[Department])
VAR WholeDept = COUNTROWS(VALUES(Items[Item])) = CALCULATE(DISTINCTCOUNT(Items[Item]), ALL(Items), Items[Department] = DeptPicked)
VAR ItemPicked = SELECTEDVALUE(Items[Item])
VAR StorePicked = SELECTEDVALUE(Items[Store])
RETURN
SWITCH(TRUE(),
    OneItem && OneStore, CALCULATE(IF([Dollars picked], SUMX(Forecasts, Forecasts[%1$s] * Forecasts[price]), SUM(Forecasts[%1$s])), Forecasts[model] = "Final forecast"),
    [Dollars picked], BLANK(),
    OneItem && EveryStore, CALCULATE(SUM(Ranges[%1$s]), Ranges[level] = "item", Ranges[item_id] = ItemPicked),
    OneStore && OneDept && WholeDept, CALCULATE(SUM(Ranges[%1$s]), Ranges[level] = "store-department", Ranges[store_id] = StorePicked, Ranges[dept_id] = DeptPicked))', b)
err <- function(m) sprintf("DIVIDE(SUMX(VALUES(Weeks[Week]), ABS([%s] - [Actual])), [Actual])", m)
table("Forecasts", c(column("week_start", "dateTime", "week_start", "Short Date", TRUE), column("item_store", "string", "item_store", hidden = TRUE), column("model", "string", "model", hidden = TRUE),
                     num(c("forecast_units", "lower_units", "upper_units", "actual_units", "forecast_dollars", "actual_dollars", "price"))),
      read_csv_m("forecasts.csv", f_cols, list(ItemStore = 'Table.SelectRows(PREV, each [level] = "item-store")', Slim = 'Table.RemoveColumns(PREV, {"level"})')),
      c(measure("Dollars picked", 'SELECTEDVALUE(Show[Show]) = "Dollars"', NULL),
        measure("Actual", 'CALCULATE(IF([Dollars picked], SUM(Forecasts[actual_dollars]), SUM(Forecasts[actual_units])), Forecasts[model] = "Final forecast")'),
        measure("Final forecast", model_dax("Final forecast")), measure("ETS", model_dax("ETS")), measure("Same week last year", model_dax("Same week last year")),
        measure("Range low", range_dax("lower_units")), measure("Range high", range_dax("upper_units")),
        measure("Forecast error", err("Final forecast"), "0.0%"), measure("Last year error", err("Same week last year"), "0.0%"), measure("Forecast bias", "DIVIDE([Final forecast] - [Actual], [Actual])", "+0.0%;-0.0%;0.0%")))
table("Ranges", c(column("week_start", "dateTime", "week_start", "Short Date", TRUE), unlist(lapply(c("level", "store_id", "dept_id", "item_id"), \(n) column(n, "string", n, hidden = TRUE))), num(c("lower_units", "upper_units"))),
      read_csv_m("forecasts.csv", c(week_start = "dateTime", level = "string", store_id = "string", dept_id = "string", item_id = "string", model = "string", lower_units = "double", upper_units = "double"),
                 list(Rows = 'Table.SelectRows(PREV, each [model] = "Final forecast" and ([level] = "item" or [level] = "store-department"))', Slim = 'Table.RemoveColumns(PREV, {"model"})')))
x_cols <- c(start_week = "dateTime", rank = "int64", item_store = "string", item_id = "string", store_id = "string", actual_units = "double", forecast_units = "double", miss_units = "double", direction = "string",
            miss_dollars = "double", weeks_outside_range = "int64", price_change = "double", likely_driver = "string")
table("Exceptions", c(column("start_week", "dateTime", "start_week", "Short Date", TRUE), column("item_store", "string", "item_store", hidden = TRUE), column("Rank", "int64", "rank", "0"), column("Item code", "string", "item_id"), column("Store code", "string", "store_id"),
                      column("Direction", "string", "direction"), column("Weeks outside range", "int64", "weeks_outside_range", "0"), column("Price change", "double", "price_change", "+0%;-0%;0%"), column("Likely driver", "string", "likely_driver"),
                      num(c("actual_units", "forecast_units", "miss_units", "miss_dollars"))), read_csv_m("exceptions.csv", x_cols, list(Titled = relabel("likely_driver", DRIVERS))),
      c(measure("Sold", "SUM(Exceptions[actual_units])"), measure("Forecast", "SUM(Exceptions[forecast_units])"), measure("Miss (units)", "SUM(Exceptions[miss_units])", "+#,##0;-#,##0;0"), measure("Miss ($)", "SUM(Exceptions[miss_dollars])", "+$#,##0;-$#,##0;$0"),
        measure("Forecast too high (units)", 'CALCULATE(SUM(Exceptions[miss_units]), KEEPFILTERS(Exceptions[Direction] = "Over"))'), measure("Forecast too low (units)", '-CALCULATE(SUM(Exceptions[miss_units]), KEEPFILTERS(Exceptions[Direction] = "Under"))'),
        measure("Items in stores", "COUNTROWS(Exceptions)"), measure("Net miss, % of sales", "DIVIDE([Miss (units)], [Sold])", "+0.0%;-0.0%;0.0%"),
        measure("Misses with a likely driver", 'VAR Gross = [Forecast too high (units)] + [Forecast too low (units)]\nVAR Known = CALCULATE([Forecast too high (units)] + [Forecast too low (units)], KEEPFILTERS(Exceptions[Likely driver] <> "No Visible Cause"))\nRETURN DIVIDE(Known, Gross)', "0%"),
        measure("Miss color", 'IF([Miss (units)] > 0, "#C4500F", "#6A4CE2")', NULL)))
a_cols <- c(test_set = "string", level = "string", segment_type = "string", segment = "string", weeks_ahead_group = "string", model = "string", actual_units = "double", abs_miss_units = "double", net_miss_units = "double")
LV <- c(total = "Total", state = "State", store = "Store", department = "Department", "store-department" = "Department in Store", item = "Item", "item-store" = "Item in Store")
rec <- function(v) paste0("[", paste0('#"', names(LV), '" = ', v, collapse = ", "), "]")
acc <- function(m) sprintf('CALCULATE(DIVIDE(SUM(Accuracy[abs_miss_units]), SUM(Accuracy[actual_units])), Accuracy[model] = "%s")', m)
table("Accuracy", c(column("Test type", "string", "test_set"), column("Level", "string", "Level name", sort = "Level order"), column("Level order", "int64", "Level order", "0", TRUE), column("Segment type", "string", "segment_type"), column("Segment", "string", "segment"),
                    column("Weeks ahead", "string", "weeks_ahead_group"), column("model", "string", "model", hidden = TRUE), num(c("actual_units", "abs_miss_units", "net_miss_units"))),
      read_csv_m("accuracy.csv", a_cols, list(Named = sprintf('Table.AddColumn(PREV, "Level name", each Record.Field(%s, [level]), type text)', rec(paste0('"', LV, '"'))), Ordered = sprintf('Table.AddColumn(PREV, "Level order", each Record.Field(%s, [level]), Int64.Type)', rec(seq_along(LV))),
        TitledTest = relabel("test_set", TESTS), TitledType = relabel("segment_type", SEGTYPES), TitledSegment = relabel("segment", SEGMENTS))),
      c(measure("Error: final forecast", acc("Final forecast"), "0.0%"), measure("Error: ETS", acc("ETS"), "0.0%"), measure("Error: driver model", acc("Driver model"), "0.0%"), measure("Error: moving average", acc("Moving average"), "0.0%"), measure("Error: same week last year", acc("Same week last year"), "0.0%"),
        measure("Points gained on last year", "100 * ([Error: same week last year] - [Error: final forecast])", "+0.0;-0.0;0.0"), measure("Accuracy: final forecast", "1 - [Error: final forecast]", "0.0%"),
        measure("Bias: final forecast", 'CALCULATE(DIVIDE(SUM(Accuracy[net_miss_units]), SUM(Accuracy[actual_units])), Accuracy[model] = "Final forecast")', "+0.0%;-0.0%;0.0%")))
table("Show", c(column("Show", "string", "Show")), '#table(type table [Show = text], {{"Units"}, {"Dollars"}})')

# ---------------------------------------------------------------- report
lit <- function(v) list(expr = list(Literal = list(Value = v))); txt <- function(s) lit(paste0("'", gsub("'", "''", s), "'")); on <- lit("true"); off <- lit("false")
color <- function(hex) list(solid = list(color = txt(hex)))
props <- function(..., selector = NULL) { o <- list(properties = list(...)); if (!is.null(selector)) o$selector <- selector; list(o) }
INK <- "#191919"; MUTED <- "#595959"; COL <- c(actual = "#191919", final = "#257DE0", ets = "#00B894", ly = "#8C8C8C", range = "#9DC8F7", over = "#F47230", under = "#6A4CE2")
fld <- function(ref, kind) { p <- regmatches(ref, regexec("^([^.]+)\\.(.+)$", ref))[[1]]; setNames(list(list(Expression = list(SourceRef = list(Entity = p[2])), Property = p[3])), kind) }
C <- function(ref, label = NULL, active = FALSE) { o <- list(field = fld(ref, "Column"), queryRef = ref, nativeQueryRef = sub("^[^.]+\\.", "", ref)); if (active) o$active <- TRUE; o$displayName <- tc(if (is.null(label)) o$nativeQueryRef else label); o }
M <- function(ref, label = NULL) { o <- list(field = fld(ref, "Measure"), queryRef = ref, nativeQueryRef = sub("^[^.]+\\.", "", ref)); o$displayName <- tc(if (is.null(label)) o$nativeQueryRef else label); o }
where <- function(ref, values) { p <- strsplit(ref, ".", fixed = TRUE)[[1]]
  list(Version = 2, From = list(list(Name = "s", Entity = p[1], Type = 0)), Where = list(list(Condition = list(In = list(Expressions = list(list(Column = list(Expression = list(SourceRef = list(Source = "s")), Property = p[2]))), Values = lapply(values, \(v) list(list(Literal = list(Value = paste0("'", v, "'"))))))))))}
filter_on <- function(ref, values, i = 1) list(name = paste0("f", i, gsub("[^a-z]", "", tolower(ref))), field = fld(ref, "Column"), type = "Categorical", filter = where(ref, values))
sort_by <- function(ref, kind, dir) list(sort = list(list(field = fld(ref, kind), direction = dir)))
title_box <- function(title, sub = NULL) c(list(title = props(show = if (is.null(title)) off else on, text = txt(if (is.null(title)) "" else tc(title)))), if (!is.null(sub)) list(subTitle = props(show = on, text = txt(sub))))
z <- 0; PAGE <- NULL
visual <- function(name, x, y, w, h, type, roles = NULL, objects = list(), title = NULL, sub = NULL, sort = NULL, filters = NULL, alt = title, box = NULL, expand = NULL) {
  z <<- z + 1; v <- list(visualType = type)
  if (!is.null(roles)) { v$query <- list(queryState = lapply(roles, \(r) list(projections = r))); if (!is.null(sort)) v$query$sortDefinition <- sort }
  if (!is.null(expand)) v$expansionStates <- expand
  if (length(objects)) v$objects <- objects
  v$visualContainerObjects <- c(title_box(title, sub), if (!is.null(alt)) list(general = props(altText = txt(alt))), box); v$drillFilterOtherVisuals <- TRUE
  out <- list("$schema" = paste0(SCHEMA, "item/report/definition/visualContainer/2.7.0/schema.json"), name = name, position = list(x = x, y = y, z = z, height = h, width = w, tabOrder = z), visual = v)
  if (!is.null(filters)) out$filterConfig <- list(filters = filters)
  put_json(out, RP, "definition/pages", PAGE, "visuals", name, "visual.json")
}
page <- function(id, label, ignore = NULL) { PAGE <<- id; z <<- 0; put_json(c(list("$schema" = paste0(SCHEMA, "item/report/definition/page/2.0.0/schema.json"), name = id, displayName = tc(label), displayOption = "FitToPage", height = 720, width = 1280),
  if (!is.null(ignore)) list(visualInteractions = lapply(ignore, \(v) list(source = v[1], target = v[2], type = "NoFilter")))), RP, "definition/pages", id, "page.json") }
run <- function(s, size = 11, bold = FALSE, col = INK) list(value = s, textStyle = c(list(fontSize = paste0(size, "pt"), color = col), if (bold) list(fontWeight = "bold")))
clear <- list(background = props(show = off), border = props(show = off))
text <- function(name, x, y, w, h, paragraphs, box = clear) visual(name, x, y, w, h, "textbox", objects = list(general = props(paragraphs = lapply(paragraphs, \(p) list(textRuns = p)))), box = box)
heading <- function(title, sub) text("heading", 24, 10, 1232, 62, list(list(run(tc(title), 18, TRUE)), list(run(sub, 10.5, col = MUTED))))
slicer <- function(name, x, y, w, ref, label, pick = NULL, single = !is.null(pick)) {
  g <- if (is.null(pick)) list() else list(general = props(filter = list(filter = where(ref, pick))))
  visual(name, x, y - 3, w, 66, "slicer", list(Values = list(C(ref, label, TRUE))), c(g, list(data = props(mode = txt("Dropdown")), selection = props(strictSingleSelect = if (single) on else off, selectAllCheckboxEnabled = off), header = props(show = on, text = txt(tc(label))))), alt = paste("Filter:", tc(label)))
}
cards <- function(name, x, y, w, h, measures) visual(name, x, y, w, h, "cardVisual", list(Data = measures), list(layout = props(orientation = lit("0D"), columnCount = lit(paste0(length(measures), "L")), alignment = txt("middle")),
  value = props(fontSize = lit("20D"), labelDisplayUnits = lit("1D"), selector = list(id = "default")), label = props(fontSize = lit("10D"), selector = list(id = "default")), outline = props(show = off, selector = list(id = "default"))), alt = "Key figures")
series <- function(cols) lapply(names(cols), \(r) list(properties = list(fill = color(cols[[r]])), selector = list(metadata = r)))
axis_off <- list(showAxisTitle = off); LATEST <- "Feb 27 to May 20, 2016 (Clean Test)"

page("exceptions", "Exceptions")
heading("Which items need a planner's attention?", "Every item in every store, ranked by how many units the 12-week forecast missed. Likely drivers show association, not proof of cause.")
slicer("test", 24, 76, 300, "Tests.Test", "Test period", LATEST); slicer("state", 332, 76, 140, "Items.State", "State"); slicer("store", 480, 76, 140, "Items.Store", "Store")
slicer("dept", 628, 76, 160, "Items.Department", "Department"); slicer("driver", 796, 76, 230, "Exceptions.Likely driver", "Likely driver"); slicer("direction", 1034, 76, 222, "Exceptions.Direction", "Over or under")
cards("figures", 24, 146, 1232, 82, list(M("Exceptions.Items in stores"), M("Exceptions.Forecast too low (units)"), M("Exceptions.Forecast too high (units)"), M("Exceptions.Net miss, % of sales"), M("Exceptions.Misses with a likely driver")))
visual("list", 24, 236, 868, 472, "tableEx", list(Values = list(C("Exceptions.Rank"), C("Exceptions.Item code", "Item"), C("Exceptions.Store code", "Store"), M("Exceptions.Sold"), M("Exceptions.Forecast"), M("Exceptions.Miss (units)"), M("Exceptions.Miss ($)"),
  C("Exceptions.Weeks outside range", "Weeks out"), C("Exceptions.Price change"), C("Exceptions.Likely driver"))),
  list(total = props(totals = off), values = list(list(properties = list(fontColor = list(solid = list(color = list(expr = fld("Exceptions.Miss color", "Measure"))))), selector = list(data = list(list(dataViewWildcard = list(matchingOption = 1))), metadata = "Exceptions.Miss (units)")))),
  "Largest misses first", "12-week totals. Minus means the forecast was too low. Weeks out: how many of the 12 fell outside the 80% range.", sort_by("Exceptions.Rank", "Column", "Ascending"))
visual("drivers", 900, 236, 356, 472, "barChart", list(Category = list(C("Exceptions.Likely driver", active = TRUE)), Y = list(M("Exceptions.Forecast too low (units)", "Too low"), M("Exceptions.Forecast too high (units)", "Too high"))),
  list(dataPoint = series(c("Exceptions.Forecast too low (units)" = COL[["under"]], "Exceptions.Forecast too high (units)" = COL[["over"]])), legend = props(show = on, position = txt("Top"), showTitle = off), categoryAxis = props(showAxisTitle = off, maxMarginFactor = lit("40L")),
       valueAxis = props(showAxisTitle = off, labelDisplayUnits = lit("1D")), labels = props(show = on, labelDisplayUnits = lit("1D"))),
  "Units missed by likely driver", "All items in the current selection", sort_by("Exceptions.Forecast too low (units)", "Measure", "Descending"))

page("explorer", "Forecast explorer")
heading("How close was the forecast, from the total down to one item?", "Pick a state, store, department or item. The 80% range appears for one item, one item in one store, or one department in one store.")
slicer("test", 24, 76, 300, "Tests.Test", "Test period", LATEST); slicer("show", 332, 76, 130, "Show.Show", "Show", "Units"); slicer("state", 470, 76, 140, "Items.State", "State"); slicer("store", 618, 76, 140, "Items.Store", "Store")
slicer("dept", 766, 76, 160, "Items.Department", "Department"); slicer("item", 934, 76, 322, "Items.Item", "Item")
cards("figures", 24, 146, 1232, 82, list(M("Forecasts.Actual", "Actual sales"), M("Forecasts.Final forecast"), M("Forecasts.Forecast bias"), M("Forecasts.Forecast error", "Weekly forecast error"), M("Forecasts.Last year error", "Weekly error using last year")))
L <- c("Forecasts.Actual" = COL[["actual"]], "Forecasts.Final forecast" = COL[["final"]], "Forecasts.Same week last year" = COL[["ly"]], "Forecasts.Range low" = COL[["range"]], "Forecasts.Range high" = COL[["range"]])
dash <- \(r, s) list(properties = list(lineStyle = txt(s)), selector = list(metadata = r))
visual("weekly", 24, 236, 720, 472, "lineChart", list(Category = list(C("Weeks.Week", active = TRUE)), Y = lapply(names(L), M)),
  list(dataPoint = series(L), lineStyles = c(props(strokeWidth = lit("2L")), list(dash("Forecasts.Range low", "dashed"), dash("Forecasts.Range high", "dashed"))), legend = props(show = on, position = txt("Top"), showTitle = off),
       categoryAxis = props(showAxisTitle = off), valueAxis = props(showAxisTitle = off, labelDisplayUnits = lit("1D"), start = lit("0D"))), "Weekly sales against the forecast", "Weeks start on Saturday")
visual("levels", 752, 236, 504, 472, "pivotTable", list(Rows = list(C("Items.State", active = TRUE), C("Items.Store", active = TRUE), C("Items.Item")), Values = list(M("Forecasts.Actual"), M("Forecasts.Final forecast", "Forecast"), M("Forecasts.Forecast bias", "Bias"), M("Forecasts.Forecast error", "Error"), M("Forecasts.Last year error", "Error, last year"))), list(rowHeaders = props(showExpandCollapseButtons = on)),
  title = "Drill from state to store to item", sub = "Error is the weekly miss at that row's level, so it grows as you drill down",
  expand = list(list(roles = list("Rows"), levels = list(list(queryRefs = list("Items.State"), isPinned = TRUE), list(queryRefs = list("Items.Store"), isCollapsed = TRUE, isPinned = TRUE), list(queryRefs = list("Items.Item"), isCollapsed = TRUE, isPinned = TRUE)))))

page("accuracy", "Accuracy and bias", ignore = list(c("segment", "bylevel"), c("segment", "table")))   # the segment filter is for the right-hand chart only
heading("Where does the forecast help, and where doesn't it?", "Error is total miss divided by units sold (WAPE), so lower is better. The clean test was scored once, after the method was frozen.")
slicer("test", 24, 76, 300, "Accuracy.Test type", "Test type", "Clean Test"); slicer("ahead", 332, 76, 180, "Accuracy.Weeks ahead", "Weeks ahead", "All"); slicer("segment", 832, 76, 424, "Accuracy.Segment type", "Segments to compare (right-hand chart)", "Volume Group")
every <- list(filter_on("Accuracy.Segment type", "All"))
E3 <- c("Accuracy.Error: final forecast" = COL[["final"]], "Accuracy.Error: ETS" = COL[["ets"]], "Accuracy.Error: same week last year" = COL[["ly"]])
visual("bylevel", 24, 146, 800, 282, "clusteredColumnChart", list(Category = list(C("Accuracy.Level", active = TRUE)), Y = list(M(names(E3)[1], "Final forecast"), M(names(E3)[2], "ETS"), M(names(E3)[3], "Same week last year"))),
  list(dataPoint = series(E3), legend = props(show = on, position = txt("Top"), showTitle = off), categoryAxis = props(showAxisTitle = off), valueAxis = props(show = off, showAxisTitle = off), labels = props(show = on, labelPrecision = lit("0L"), fontSize = lit("9D"))),
  "Error by level", sort = sort_by("Accuracy.Level", "Column", "Ascending"), filters = every)
visual("bysegment", 832, 146, 424, 282, "clusteredBarChart", list(Category = list(C("Accuracy.Segment", active = TRUE)), Y = list(M("Accuracy.Points gained on last year"))),
  list(dataPoint = props(fill = color(COL[["final"]])), categoryAxis = props(showAxisTitle = off, maxMarginFactor = lit("40L")), valueAxis = props(show = off, showAxisTitle = off), labels = props(show = on)),
  "Forecast value added by segment", "Points of error removed against last year, items in stores", sort_by("Accuracy.Points gained on last year", "Measure", "Descending"))
visual("table", 24, 436, 800, 272, "tableEx", list(Values = list(C("Accuracy.Level"), M("Accuracy.Error: final forecast", "Final"), M("Accuracy.Error: ETS", "ETS"), M("Accuracy.Error: driver model", "Driver"), M("Accuracy.Error: moving average", "Moving avg"),
  M("Accuracy.Error: same week last year", "Last year"), M("Accuracy.Points gained on last year", "Value added"), M("Accuracy.Bias: final forecast", "Bias"))), list(total = props(totals = off)), "Error for every model, with value added and bias",
  sort = sort_by("Accuracy.Level", "Column", "Ascending"), filters = every)
p <- function(b, s) list(run(paste0(tc(sub("[.]$", "", b)), ": "), 11, TRUE), run(s, 11))
text("reading", 832, 436, 424, 272, list(list(run(tc("What the clean test showed"), 12, TRUE)),
  p("It helped most item by item.", "Error for items in stores was 43.8%, against 70.6% using last year."),
  p("ETS did as well or better.", "The 0.6-point lead for items in stores is within luck, and ETS won at every other level."),
  p("It ran low.", "The forecast was 9.7% under actual sales, mostly because of the driver model.")), box = NULL)

page("method", "Method and limits")
heading("How the forecast was built, and what it can't tell you", "150 Foods items in 10 Walmart stores in California, Texas and Wisconsin, by week")
p <- function(b, s) list(run(paste0(tc(sub("[.]$", "", b)), ": "), 12.5, TRUE), run(s, 12.5))
panel <- function(name, x, y, w, h, title, items) text(name, x, y, w, h, c(list(list(run(tc(title), 13, TRUE))), items), box = NULL)
panel("how", 24, 80, 608, 628, "Method", list(
  p("Items.", "50 high, 50 medium and 50 low sellers, drawn at random using only sales from before the test year."),
  p("Final forecast.", "The plain average of three forecasts for each item in each store: a driver model, ETS, and a 13-week moving average."),
  p("Driver model.", "A regression with ARIMA errors that uses SNAP food-benefit days and price against the item's recent usual price. Holidays were tested and left out because they didn't help."),
  p("Higher levels.", "Item forecasts are added up, so every total agrees. Min trace reconciliation was tested and was not clearly better."),
  p("80% range.", "Based on past misses. On the clean test it held 82% of the time for items in stores. It is not shown for totals, states, stores or whole departments, because there it held far too rarely."),
  p("Test design.", "Four 12-week tests. Choices were made on the year before. Three tests were looked at during development. The fourth, February 27 to May 20, 2016, was scored once after the method was frozen."),
  p("Measures.", "Error is WAPE: total absolute miss divided by units sold. Accuracy is 1 minus that. Bias below zero means the forecast was too low. Value added is the error removed against the same week last year.")))
panel("limits", 648, 80, 608, 628, "Limits", list(
  p("Sales are not demand.", "There are no stock records. A zero could be an empty shelf, so true demand may be higher."),
  p("No promotion flag.", "Price cuts show up in the prices. Displays, ads and other promotions don't."),
  p("Items are anonymous.", "There are no names or pack sizes, so results can't be explained with product knowledge."),
  p("Prices are treated as planned.", "The forecast uses the price actually charged in each future week. A planner would need to have set it in advance."),
  p("One clean test.", "It covers a single 12-week season. Another season could go differently."),
  p("Drivers are likely, not proven.", "Labels come from simple rules applied after the fact. About 40% of the largest misses have no visible cause."),
  p("The data ends in May 2016.", "Patterns may have changed since."),
  p("Source.", "M5 Forecasting - Accuracy, Kaggle: kaggle.com/competitions/m5-forecasting-accuracy. Walmart did not review this work.")))

put_json(list("$schema" = paste0(SCHEMA, "item/report/definition/pagesMetadata/1.0.0/schema.json"), pageOrder = c("exceptions", "explorer", "accuracy", "method"), activePageName = Sys.getenv("M5_PAGE", "exceptions")), RP, "definition/pages/pages.json")
put_json(list("$schema" = paste0(SCHEMA, "item/report/definition/versionMetadata/1.0.0/schema.json"), version = "2.0.0"), RP, "definition/version.json")
THEME <- "PlannerTheme.json"
put_json(list("$schema" = paste0(SCHEMA, "item/report/definition/report/3.0.0/schema.json"),
  themeCollection = list(customTheme = list(name = THEME, reportVersionAtImport = list(visual = "2.7.0", report = "3.0.0", page = "2.0.0"), type = "RegisteredResources")),
  resourcePackages = list(list(name = "RegisteredResources", type = "RegisteredResources", items = list(list(name = THEME, path = THEME, type = "CustomTheme")))),
  settings = list(useStylableVisualContainerHeader = TRUE, defaultDrillFilterOtherVisuals = TRUE, useEnhancedTooltips = TRUE)), RP, "definition/report.json")
solid <- \(h) list(solid = list(color = h))
put_json(list(name = "Planner", dataColors = c("#257DE0", "#F47230", "#00B894", "#F2A600", "#EE7FAC", "#008A17", "#6A4CE2", "#EC4647"), background = "#FFFFFF", foreground = INK, tableAccent = "#257DE0",
  textClasses = list(title = list(fontFace = "Segoe UI Semibold", fontSize = 12, color = INK), label = list(fontFace = "Segoe UI", fontSize = 10, color = "#404040"), callout = list(fontFace = "Segoe UI Semibold", fontSize = 20, color = INK), header = list(fontFace = "Segoe UI Semibold", fontSize = 11, color = INK)),
  visualStyles = list("*" = list("*" = list(background = list(list(show = TRUE, color = solid("#FFFFFF"), transparency = 0)), border = list(list(show = TRUE, color = solid("#E3E3E3"), radius = 6)), subTitle = list(list(fontSize = 9, fontColor = solid(MUTED))))),
    page = list("*" = list(background = list(list(color = solid("#F6F6F4"), transparency = 0)))),
    tableEx = list("*" = list(grid = list(list(gridVertical = FALSE, rowPadding = 3)), columnHeaders = list(list(bold = TRUE, wordWrap = TRUE)))))), RP, "StaticResources/RegisteredResources", THEME)
put_json(list("$schema" = paste0(SCHEMA, "item/report/definitionProperties/2.0.0/schema.json"), version = "4.0", datasetReference = list(byPath = list(path = paste0("../", SM)))), RP, "definition.pbir")
put_json(list("$schema" = paste0(SCHEMA, "pbip/pbipProperties/1.0.0/schema.json"), version = "1.0", artifacts = list(list(report = list(path = RP))), settings = list(enableAutoRecovery = TRUE)), paste0(NAME, ".pbip"))
put(c("# Power BI's local cache holds the Kaggle data, so it stays off GitHub", "**/.pbi/localSettings.json", "**/.pbi/cache.abf"), ".gitignore")
if (file.exists(Sys.getenv("M5_EXTRA"))) source(Sys.getenv("M5_EXTRA"))   # used only for a test copy
cat("Wrote", length(list.files(ROOT, recursive = TRUE)), "files to", ROOT, "\n")
