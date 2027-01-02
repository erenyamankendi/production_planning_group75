# Accepted column names of uploaded files. Only here a header becomes a quantity of a calculation.
# A header fits a quantity when it is one of the names below, alone or with one of the listed units behind it. Upper and
# lower case, spaces, "_", "-", brackets and Turkish letters make no difference. Any other header is not used until the
# user chooses it, because one more word can change the meaning: an order cancellation cost is not the cost of an order.
# To accept another name, add it here.

# The header in the form of the lists: "Sipariş maliyeti (TL)" gives siparismaliyetitl and "Cost/order ($)" gives
# costperorderusd. The signs %, / and $ count as words. A header with other symbols or foreign letters fits nothing.
pp_header_key <- function(headers) {
  headers <- enc2utf8(as.character(headers))
  signs <- c("US$" = "usd", "$" = "usd", "\u20ac" = "eur", "\u20ba" = "tl", "\u00a3" = "gbp", "%" = "percent", "/" = "per")
  for (sign in names(signs)) headers <- gsub(sign, paste0(" ", signs[[sign]], " "), headers, fixed = TRUE)
  key <- ap_header_key(headers)
  left <- gsub("[\u00e7\u011f\u0131\u00f6\u015f\u00fc\u00c7\u011e\u0130\u00d6\u015e\u00dc]", "", headers, perl = TRUE)
  key[grepl("[^\\x00-\\x7F\\p{P}\\p{Z}\\p{C}\\p{M}]", left, perl = TRUE)] <- ""
  key
}

# pp_names(names, units): every name alone and with every unit behind it.
# pp_each("usd", "unit"): usd, perunit, usdperunit and perunitusd, as in ($), per unit, ($/unit) and per unit ($). A unit
# without money or "per" is left out, because Setup order and Price unit are other columns.
pp_join <- function(...) as.vector(outer(..., paste0))
pp_names <- function(names, units = character()) c(names, pp_join(names, units))
pp_each <- function(first, words) c(first, paste0("per", words), pp_join(first, paste0("per", words)), pp_join(paste0("per", words), first))
pp_often <- function(...) pp_join(c("annual", "yearly", "monthly", "weekly", "daily"), c(...))
pp_often_tr <- function(...) pp_join(c("yillik", "aylik", "haftalik", "gunluk"), c(...))
pp_money <- c("usd", "eur", "euro", "try", "tl", "lira", "gbp", "dollar", "dollars")
pp_pieces <- c("unit", "units", "pc", "pcs", "piece", "pieces", "item", "adet", "birim")
pp_years <- c("year", "yr", "yil")
# Demand_year is not in the list, because it can also be the year of the demand.
pp_rates <- c(pp_each(c("units", "pcs", "pieces", "adet"), c("day", "week", "month", pp_years, "gun", "hafta", "ay")), "annual", "yearly", "yillik")

# Item list of Inventory Planning. Names of the item come after its codes, so they are used only without a code. A letter
# behind a name is the symbol of the page or the course, as in Holding cost h. It stands without a unit, because K$ is 1000 $.
pp_item_columns <- list(
  code = c("itemcode", "item", "itemno", "itemnumber", "itemid", "code", "sku", "skucode", "stockcode", "part", "partcode", "partno", "partnumber", "product",
    "productcode", "productno", "productid", "materialcode", "kod", "urunkodu", "urun", "stokkodu", "malzemekodu", "malzeme", "parcakodu",
    "itemname", "productname", "name", "urunadi", "malzemeadi"),
  order_cost = pp_names(c("orderingcost", "ordercost", "setupcost", "orderingpersetupcost", "orderingsetupcost", "orderingcosts", "setupcosts",
    "fixedorderingcost", "fixedordercost", "fixedsetupcost", "costperorder", "costpersetup", "ordering", "setup",
    "siparismaliyeti", "siparisvermemaliyeti", "siparisbasinamaliyet", "hazirlikmaliyeti"), c(pp_each(pp_money, c("order", "setup", "siparis")), "s", "k")),
  holding = pp_names(c("holdingcost", "holdingcosts", "carryingcost", "unitholdingcost", "inventoryholdingcost", "inventorycarryingcost", "annualholdingcost", "annualcarryingcost",
    pp_join(c("", "birim", "yillik"), c("stoktutmamaliyeti", "stokbulundurmamaliyeti", "eldetutmamaliyeti", "eldebulundurmamaliyeti"))),
    c(pp_each(pp_money, c(pp_years, pp_names(pp_pieces, paste0("per", pp_years)))), "h")),
  production = pp_names(c("productionrate", pp_often("productionrate"), "prodrate", "production", "dailyproduction", "uretimhizi", pp_often_tr("uretimhizi")), c(pp_rates, "p")),
  lead_time = pp_names(c("leadtime", "lead", "teminsuresi", "tedariksuresi"), c("day", "days", "week", "weeks", "month", "months", pp_years, "years", "workingdays",
    "indays", "inweeks", "inmonths", "gun", "isgunu", "hafta", "ay", "l")),
  demand = pp_names(c("demand", "demandrate", "usage", pp_often("demand", "demandrate", "usage"), "quantity", "qty", "sales",
    "talep", "talepmiktari", "talephizi", pp_often_tr("talep", "talepmiktari"), "satis", "miktar"), c(pp_rates, "d")),
  unit_cost = pp_names(c("unitcost", "cost", "unitprice", "price", "unitvalue", "costperunit", "priceperunit", "purchaseprice", "purchasecost", "unitpurchasecost",
    "birimmaliyet", "birimmaliyeti", "maliyet", "birimfiyat", "birimfiyati", "fiyat", "satinalmafiyati"), c(pp_each(pp_money, pp_pieces), "c")))

# Demand distribution of Newsvendor.
pp_distribution_columns <- list(demand = pp_names(c("demand", "talep"), c("units", "pcs", "pieces", "adet")), probability = pp_names(c("probability", "prob", "olasilik"), "percent"),
  frequency = c("frequency", "freq", "frekans", "count"))

# Series of Forecasting. Without one of these names, a file with a period and one column of numbers needs no question.
pp_series_columns <- pp_names(c("demand", "talep", "sales", "satis", "failures", "cars"), c("units", "pcs", "pieces", "adet"))

# Planning file of Aggregate Planning. A name of hours asks for the working days per hour and Working time for its unit.
ap_days_headers <- c("daycount", "days", "workingday", "workingdays", "workday", "workdays",
                     "businessdays", "numberofworkingdays", "numberofworkdays",
                     "calismagunu", "calismagunleri", "calismagunusayisi", "isgunu", "isgunleri", "isgunusayisi", "gunsayisi")
ap_hours_headers <- c("workinghour", "workinghours", "workhour", "workhours", "numberofworkinghours",
                      "calismasaati", "calismasaatleri", "issaati", "mesaisaati")
pp_planning_columns <- list(
  period = c("period", "periodname", "periodnames", "periodlabel", "month", "monthname", "quarter", "week", "year", "day", "date", "time",
    "donem", "donemadi", "tarih", "ay", "hafta", "ceyrek", "yil"),
  demand = c("demand", "demandforecast", "demandforecasts", "forecastdemand", "forecasteddemand",
    "forecast", "forecasts", "talep", "taleptahmini", "tahmin", "tahminler", "tahminedilentalep"),
  days = c(ap_days_headers, ap_hours_headers, "workingtime", "worktime", "calismasuresi"))

# Site costs of Facility Location.
pp_site_cost_columns <- list(Fixed = pp_names(c("fixed", "fixedcost", "fixedcosts", "annualfixedcost"), c(pp_each(pp_money, pp_years), "f")),
  Variable = pp_names(c("variable", "variablecost", "variablecosts", "unitvariablecost"), c(pp_each(pp_money, pp_pieces), "v")))

# Parts of names. They never give a value to a calculation without a word on the page. They suggest the section and the
# worksheet of a file, and in Newsvendor and Site costs, which have no boxes to choose a column, the page says how the
# column is read. An item list has a code and a price, whatever their names are.
pp_likely_parts <- list(
  items = c(code = "^(?!.*(cost|price|demand|rate|maliyet|fiyat|talep)).*(item|code|sku|part|product(?!ion)|name|kod|urun|malzeme)",
    unit_cost = "^(?!.*(order|setup|hold|carry|total|siparis|toplam)).*(price|cost|value|maliyet|fiyat)"),
  distribution = c(demand = "^(demand|talep)", probability = "^(prob|olasilik)", frequency = "^(freq|frekans|counts?$)"),
  site_costs = c(Fixed = "^fixed", Variable = "^variable"))
pp_likely_items <- function(headers) all(vapply(pp_likely_parts$items, function(part) any(grepl(part, ap_header_key(headers), perl = TRUE)), logical(1)))
pp_read_as <- function(column, quantity) sprintf("The column %s is read as %s. If this is wrong, change its name in the file.", column, quantity)

# The headers that fit every quantity, in the order of its names. None or several mean that the user has to choose. Excel
# columns with the same name are read as Demand (B) and Demand (D), so they fit together.
pp_fitting_columns <- function(headers, quantities) {
  plain <- sub(" [(][A-Z]{1,3}[)]$", "", headers)
  keys <- pp_header_key(ifelse(plain %in% plain[duplicated(plain)], plain, headers))
  lapply(quantities, function(names) {
    place <- match(keys, names)
    headers[order(place)][seq_len(sum(!is.na(place)))]
  })
}

# The time units that a header names (Monthly demand, Lead time (weeks)), or character(). known: the header is in the lists
# above, so a time at its start or end is also found when the words are written together (monthlydemand).
pp_header_times <- function(header, known = FALSE) {
  forms <- list(day = c("day", "days", "daily", "gun", "gunu", "gunluk", "isgunu"), week = c("week", "weeks", "weekly", "wk", "wks", "hafta", "haftalik"),
    month = c("month", "months", "monthly", "mo", "mos", "ay", "aylik"), quarter = c("quarter", "quarters", "quarterly", "ceyrek", "ceyreklik"),
    hour = c("hour", "hours", "hourly", "hr", "hrs", "saat", "saatlik"), year = c("year", "years", "yearly", "annual", "yr", "yrs", "yil", "yillik"))
  any_form <- paste(unlist(forms), collapse = "|")
  words <- c(ap_header_words(header)[[1L]], if (known) regmatches(pp_header_key(header), gregexpr(sprintf("^(%s)|(%s)$", any_form, any_form), pp_header_key(header)))[[1L]])
  names(forms)[vapply(forms, function(form) any(words %in% form), logical(1))]
}
