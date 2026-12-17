# Scoping ####

#' Modifying networks scope
#' @name modif_scope
#' @description
#'   These functions offer tools for transforming manynet-consistent objects
#'   (matrices, igraph, tidygraph, or network objects).
#'   Transforming means that the returned object may have different dimensions
#'   than the original object.
#' 
#'   - `to_ego()` scopes a network into the local neighbourhood of a given node.
#'   - `to_component()` scopes a network to a single one of its components,
#'   either the `component`th largest or the one containing a named node.
#'   It is the singular counterpart of `to_components()`,
#'   which returns a list of all of them, largest first.
#'   - `to_giant()` scopes a network into one including only the main component
#'   and no smaller components or isolates.
#'   It is a wrapper, such that `to_giant(.data)` is `to_component(.data, 1)`.
#'   - `to_time()` scopes a network to the network as it stood at a given
#'   moment, in whichever of the ways set out in the Time section it records
#'   time. `to_wave()` is an alias, using the wave-based vocabulary of
#'   `net_waves()` and `to_waves()`. For one network per moment, see
#'   [to_times()].
#'   - `to_reporter()` scopes a cognitive social structure to the report of
#'   one of its reporters. For one network per reporter, see
#'   [to_reporters()].
#'   - `to_subgraph()` scopes a network into a subgraph by filtering on some node-related logical statement.
#'   - `to_blockmodel()` reduces a network to the ties between the blocks of a
#'   given partition membership vector.
#' @details
#'   Not all functions have methods available for all object classes.
#'   Below are the currently implemented S3 methods:
#'  
#'   ```{r, echo = FALSE, comment=""}
#'   available_methods(collect_functions("to_.*(ego|component$|subgraph|blockmodel|reporter$)"))
#'   ```
#' @template param_data
#' @template fam_modif
NULL

#' @rdname modif_scope
#' @param node Name or index of node.
#' @param max_dist The maximum breadth of the neighbourhood.
#'   By default 1.
#' @param min_dist The minimum breadth of the neighbourhood.
#'   By default 0. 
#'   Increasing this to 1 excludes the ego,
#'   and 2 excludes ego's direct alters.
#' @template param_dir
#' @export
to_ego <- function(.data, node, max_dist = 1, min_dist = 0,
                   direction = c("out","in")) UseMethod("to_ego")

#' @export
to_ego.default <- function(.data, node, max_dist = 1, min_dist = 0,
                           direction = c("out","in")){
  as_input(.data, to_ego, node, max_dist = max_dist, min_dist = min_dist,
           direction = direction)
}

#' @export
to_ego.igraph <- function(.data, node, max_dist = 1, min_dist = 0,
                          direction = c("out","in")){
  as_igraph(.to_ego_subgraph(.data, node, max_dist, min_dist, direction))
}

#' @export
to_ego.tbl_graph <- function(.data, node, max_dist = 1, min_dist = 0,
                             direction = c("out","in")){
  existname <- net_name(.data, prefix = "from")
  out <- as_tidygraph(.to_ego_subgraph(.data, node, max_dist, min_dist,
                                       direction))
  add_info(out, name = paste("Ego network of", node, existname)) |>
    .record_exclusion(.data, paste("outside the ego network of", node),
                      "nodes")
}

#' @export
to_ego.stocnet <- function(.data, node, max_dist = 1, min_dist = 0,
                           direction = c("out","in")){
  existname <- net_name(.data, prefix = "from")
  keep_nodes(.data, .to_ego_ids(.data, node, max_dist, min_dist, direction)) |>
    add_info(name = paste("Ego network of", node, existname)) |>
    .record_exclusion(.data, paste("outside the ego network of", node),
                      "nodes")
}

# The indices of the nodes in the neighbourhood, for the classes that rebuild
# from a nodelist rather than from a graph.
.to_ego_ids <- function(.data, node, max_dist, min_dist, direction){
  direction <- match.arg(direction, c("out","in"))
  # A step from a node to another through a hyperedge is two steps where the
  # hyperedge is a node itself, as a step through the other mode is.
  if(is_twomode(.data) || is_hypergraph(.data)) max_dist <- max_dist*2
  sort(as.integer(igraph::ego(as_igraph(.data), order = max_dist,
                              nodes = node, mindist = min_dist,
                              mode = direction)[[1]]))
}

# Obtains the neighbourhood of just this node.
# Note that to_egos() would obtain the neighbourhood of every node in the
# network before discarding all but this one, which does not scale.
.to_ego_subgraph <- function(.data, node, max_dist, min_dist, direction){
  direction <- match.arg(direction, c("out","in"))
  if(is_twomode(.data)) max_dist <- max_dist*2
  out <- igraph::make_ego_graph(as_igraph(.data), order = max_dist,
                                nodes = node, mindist = min_dist,
                                mode = direction)[[1]]
  out
}

#' @rdname modif_scope
#' @param time A moment at which to present the network.
#'   A moment beyond the last one the network records reverts to the last,
#'   except in an interval network, which is defined between the moments it
#'   records as well as at them.
#' @section Time:
#'   Two things about how a network records time are independent of each
#'   other, and the network is scoped to a moment by both of them.
#'
#'   How a moment is *represented* can be read from the ties. A network either
#'   stamps each tie with the point it was recorded at, in a 'time' column, or
#'   states the interval each tie lasts over, in 'begin' and 'end' columns.
#'
#'   How a moment *relates to the one before it* cannot be read from the ties,
#'   and the network declares it in `info$update`. Where this is "replace",
#'   which it is by default, each moment re-states the ties, so the network at
#'   a moment is the ties stamped with it. Where it is "increment", each row
#'   is a change to a tie's value, so the network at a moment is every row up
#'   to and including it, accumulated, and a tie that has accumulated to zero
#'   is no longer a tie. An interval tie carries its own lifespan, so nothing
#'   is declared about it: it is active at a moment where it began at or
#'   before that moment and has not yet ended (`begin <= time < end`, the
#'   half-open convention shared with `network::networkDynamic`, so a tie that
#'   ends and one that begins at the same instant do not overlap). A tie with
#'   no 'end' is right-censored, and active from its beginning onwards.
#'
#'   `info$observation` records a third thing, how densely the network is
#'   observed: a "panel" of a few complete re-observations, or a stream of
#'   many "event" records. This describes a network rather than scoping it.
#'   The two go together without entailing each other: a panel re-observes
#'   the whole network at each wave and so is usually "replace", and an event
#'   stream is often "increment", but an event that states a value afresh is
#'   "replace" too. `is_longitudinal()` marks the first, `is_dynamic()` the
#'   second, and no network is both.
#'
#'   In every case the nodal changes recorded up to the moment are applied,
#'   and a layer that states something holding throughout is carried into
#'   whichever moment is asked for, since such a layer is a constant covariate
#'   rather than an observation of that moment. A layer holds throughout where
#'   the network declares it "cross-sectional", or where it records that layer
#'   at a single moment while another layer spans several.
#' @param window The width of a window of the moments up to `time`, or
#'   `NULL` (the default) for no window.
#'   Two widths, `c(before, after)`, give a window that also reaches past
#'   `time`, so that `c(15, 15)` gives a window centred on `time`.
#'   A width is in the units of the moments the network records:
#'   waves, years, or days where the moments are dates
#'   (or seconds where they are date-times).
#'   A `difftime`, such as `as.difftime(30, units = "days")`, is also accepted.
#' @param kernel How each tie in a `window` is weighted by its distance
#'   from `time`.
#'   `"uniform"` (the default) weights every tie in the window the same,
#'   and so leaves the ties as they are.
#'   `"triangular"`, `"epanechnikov"`, and `"gaussian"` give a tie less weight
#'   the further it is from `time`.
#'   Only used with a `window`.
#' @section Windows:
#'   A `window` asks for a third thing: not the state of the network at a
#'   moment, but the ties recorded in a period that ends at it.
#'   A `window` of width \eqn{w} holds the ties recorded after
#'   `time - w` and up to and including `time`, so it looks back only,
#'   and never holds a tie recorded after `time`.
#'   In a panel, `window = 1` holds the wave at `time`,
#'   and `window = 2` that wave and the one before it.
#'   An infinite window, `window = Inf`, holds every tie recorded up to `time`.
#'
#'   Two widths, `window = c(before, after)`, also hold the ties recorded
#'   after `time` and up to and including `time + after`.
#'   With equal widths the window is centred on `time`, a smoother that
#'   describes the network around a moment without a lag.
#'   But a network so made holds ties that were recorded after `time`,
#'   so do not use it where the network at `time` must only know its past,
#'   as a predictor in a model does.
#'
#'   A window holds its ties whatever `info$update` declares:
#'   the ties are neither accumulated nor carried forward,
#'   and each row in the window stays a tie of its own,
#'   so a pair recorded twice in the window is tied twice.
#'   As without a window, the 'time' stamp is dropped from the result,
#'   since the network that is returned no longer varies in time,
#'   and `time` is not reverted to the last moment the network records.
#'
#'   An interval tie is in the window where its interval overlaps the window,
#'   and its distance from `time` is the distance from `time` to the nearest
#'   moment of its interval, so a tie active at `time` is at no distance.
#'
#'   A `kernel` other than "uniform" multiplies the tie's 'weight'
#'   by the kernel value, or gives an unweighted tie the kernel value as its
#'   'weight'. Where \eqn{u} is the distance of the tie from `time` over the
#'   width of the window on that side of `time`, the kernel values are
#'   \eqn{1 - u} ("triangular"), \eqn{1 - u^2} ("epanechnikov"), and
#'   \eqn{\exp(-2u^2)} ("gaussian", which puts the far edge of the window at
#'   two standard deviations).
#'   Each kernel is 1 at `time`, so a tie at `time` keeps its weight,
#'   and in an infinite window every tie keeps its weight.
#'   A tie that the kernel weights at zero, at the far edge of a triangular or
#'   epanechnikov window, is dropped.
#'   A layer that holds throughout is carried in with its weight unchanged.
#' @seealso [to_times()] for one network per moment, and [net_times()] for how
#'   many moments there are to ask for.
#' @examples
#'   # The ties a panel observed in a given wave:
#'   to_time(ison_monks, 2)
#'   # The ties an interval network held in a given year:
#'   to_time(irps_wwi, 1901)
#'   # The state an event network had accumulated to by a given day:
#'   to_time(irps_nuclear, as.Date("2011-04-01"))
#'   # The statements made in the 30 days up to that day,
#'   # weighted down the longer ago they were made:
#'   to_time(irps_nuclear, as.Date("2011-04-01"), window = 30,
#'           kernel = "triangular")
#'   # The statements made in the 15 days either side of that day:
#'   to_time(irps_nuclear, as.Date("2011-04-01"), window = c(15, 15))
#' @export
to_time <- function(.data, time = NULL, window = NULL,
                    kernel = "uniform") UseMethod("to_time")

#' @export
to_time.default <- function(.data, time = NULL, window = NULL,
                            kernel = "uniform"){
  as_input(.data, to_time, time = time, window = window, kernel = kernel)
}

#' @export
to_time.igraph <- function(.data, time = NULL, window = NULL,
                           kernel = "uniform"){
  as_igraph(.to_time(as_tidygraph(.data), time, window, kernel))
}

#' @export
to_time.tbl_graph <- function(.data, time = NULL, window = NULL,
                              kernel = "uniform"){
  .to_time(.data, time, window, kernel)
}

#' @export
to_time.stocnet <- function(.data, time = NULL, window = NULL,
                            kernel = "uniform"){
  # A stocnet holds what it knows about itself alongside its ties, so it is
  # scoped in place rather than routed through another class and back, which
  # is what would otherwise drop its info, its changes, and its missings.
  .to_time(.data, time, window, kernel)
}

#' @rdname modif_scope
#' @export
to_wave <- to_time

#' @rdname modif_scope
#' @param reporter Label or index of the node whose report on the network
#'   is to be retained, in a cognitive social structure.
#' @examples
#' css <- as_stocnet(array(rbinom(27, 1, 0.5), c(3, 3, 3)), over = "by")
#' to_reporter(css, 2)
#' @export
to_reporter <- function(.data, reporter) UseMethod("to_reporter")

#' @export
to_reporter.default <- function(.data, reporter){
  .as_class_of(to_reporter.stocnet(as_stocnet(.data), reporter), .data)
}

#' @export
to_reporter.array <- function(.data, reporter){
  as_matrix(to_reporter.stocnet(as_stocnet(.data, over = "by"), reporter))
}

#' @export
to_reporter.stocnet <- function(.data, reporter){
  if(!.names_reporters(.data)){
    snet_info("This network names no reporter for its ties, so is one view.")
    return(.data)
  }
  .check_reports(.data)
  if(missing(reporter) || length(reporter) != 1)
    snet_abort("Please name the one node whose report is to be retained.")
  n <- as.numeric(net_nodes(.data))
  r <- if(is.character(reporter)) match(reporter, .data$nodes[["label"]]) else
    as.integer(reporter)
  if(is.na(r) || r < 1 || r > n)
    snet_abort("There is no node {.val {reporter}} in this network.")
  .reporter_slice(.data, r)
}

# The network as it stood at a moment, whichever way it records time.
# The representation is tested first, since an interval tie carries its own
# lifespan and so says nothing about how it relates to the moment before it.
.to_time <- function(.data, time = NULL, window = NULL, kernel = "uniform"){
  if(is.null(time))
    snet_abort(paste("Please supply a {.arg time} to scope to,",
                     "or use {.fn to_times} for one network per moment."))
  kernel <- .check_kernel(kernel, window)
  rule <- .time_rule(.data)
  # The globals are scoped whatever the ties do, since a global variable
  # records its own moments and does not read them off the ties.
  if(rule == "none") return(.scope_globals(.data, time))
  out <- .apply_changes_at(.data, time)
  if(is.null(window)){
    at <- .clamp_time(.data, time, rule)
    out <- switch(rule,
                  interval = .active_at(out, at),
                  increment = .slice_at(out, .stamp_of(out), at),
                  replace = .stamped_at(out, at))
    tied <- paste("not tied at time", time)
  } else {
    out <- .windowed_at(out, time, window, kernel, rule)
    tied <- .window_label(window, time)
  }
  # the nodes and the ties are dropped by two different criteria, so each
  # is recorded on its own rather than summed into one figure
  out <- .scope_globals(out, time)
  out <- .scope_missings(out, time)
  out |>
    .record_exclusion(.data, paste("not present at time", time), "nodes") |>
    .record_exclusion(.data, tied, "ties")
}

# The kernels a window can weight its ties by. Each is 1 at `time`, so that a
# tie recorded at the moment asked for keeps its weight.
.kernels <- c("uniform", "triangular", "epanechnikov", "gaussian")

.check_kernel <- function(kernel, window){
  if(!is.character(kernel) || length(kernel) != 1 || !kernel %in% .kernels)
    snet_abort(c("{.arg kernel} must be one of {.or {.val {(.kernels)}}}.",
                 "x" = "It is {.val {kernel}}."))
  if(!is.null(window)){
    widths <- as.numeric(window)
    ok <- length(widths) %in% 1:2 &&
      (is.numeric(window) || inherits(window, "difftime")) &&
      !anyNA(widths) && widths[1] > 0 && all(widths >= 0)
    if(!ok)
      snet_abort(c(paste("{.arg window} must be a positive width,",
                         "or two widths: before and after {.arg time}."),
                   "i" = "For example, {.code window = c(15, 15)}."))
  } else if(kernel != "uniform")
    snet_warn(c("A {.arg kernel} weights only the ties in a {.arg window}.",
                "i" = "Without a {.arg window}, the ties are not weighted."))
  kernel
}

# The criterion a window excludes ties by, for the record of transformations.
.window_label <- function(window, time){
  widths <- if(inherits(window, "difftime"))
    paste(as.numeric(window), units(window)) else as.character(window)
  if(length(widths) == 1)
    paste("not tied in the", widths[1], "up to time", time) else
      paste("not tied from", widths[1], "before to", widths[2],
            "after time", time)
}

# A moment on the numeric scale its network counts time on: days for dates,
# seconds for date-times, and the numbers themselves for waves and years.
# A moment given as text is read on the scale of the network's own moments.
.time_number <- function(x, like){
  if(inherits(like, "Date") && !inherits(x, "Date")) x <- as.Date(x)
  if(inherits(like, "POSIXt") && !inherits(x, "POSIXt")) x <- as.POSIXct(x)
  as.numeric(x)
}

# A window's widths before and after `time`, on the scale of the moments it is
# placed among. A single width looks back only.
.window_widths <- function(window, like){
  if(inherits(window, "difftime"))
    window <- as.numeric(window,
                         units = if(inherits(like, "POSIXt")) "secs" else "days")
  window <- as.numeric(window)
  if(length(window) == 1) c(window, 0) else window
}

# The ties recorded within a window around a moment, weighted by their
# distance from it. The window reaches back after `time - before` and forward
# up to and including `time + after`, so a single width of w holds w moments
# of a panel. Each row stays a tie, whether the network re-states or
# increments its ties, since a window asks for what was recorded in a period
# rather than for the state the network had reached by then.
.windowed_at <- function(.data, time, window, kernel, rule){
  atts <- net_tie_attributes(.data)
  if(rule == "interval"){
    begin <- .bare_time(tie_attribute(.data,
                                      intersect(c("begin", "beg", "start"),
                                                atts)[1]))
    end <- if("end" %in% atts) .bare_time(tie_attribute(.data, "end")) else
      rep(NA, length(begin))
    at <- .time_number(time, begin)
    widths <- .window_widths(window, begin)
    begin <- as.numeric(begin)
    end <- as.numeric(end)
    end[is.na(end)] <- Inf
    # A tie that lasts over [begin, end) overlaps the window where it begins
    # by its far end and ends after its near one. The distance is to the
    # nearest moment of the interval, which is zero for a tie active at `time`.
    keep <- begin <= at + widths[2] & end > at - widths[1]
    ahead <- begin > at
    dist <- ifelse(ahead, begin - at, pmax(0, at - end))
    stamp <- NA
  } else {
    stamp <- .stamp_of(.data)
    if(is.na(stamp)) return(.data)
    moments <- .bare_time(tie_attribute(.data, stamp))
    widths <- .window_widths(window, moments)
    offset <- as.numeric(moments) - .time_number(time, moments)
    keep <- offset > -widths[1] & offset <= widths[2]
    ahead <- offset > 0
    dist <- abs(offset)
  }
  # The distance is read against the width of the window on its side of `time`.
  side <- ifelse(ahead, widths[2], widths[1])
  weights <- .kernel_weights(ifelse(side > 0, dist / side, 1), kernel)
  # A layer that holds throughout is in every window, at its full weight.
  invariant <- .invariant_layers(.data)
  layer <- intersect(c("layer", "type"), atts)[1]
  if(length(invariant) && !is.na(layer)){
    always <- as.character(tie_attribute(.data, layer)) %in% invariant
    keep <- keep | always
    weights[always] <- 1
  }
  keep <- which(keep & weights > 0)
  out <- .keep_ties_of(.data, keep)
  if(kernel != "uniform"){
    weights <- weights[keep]
    if("weight" %in% atts)
      weights <- as.numeric(tie_attribute(out, "weight")) * weights
    out <- mutate_ties(out, weight = !!weights)
  }
  if(!is.na(stamp)) out <- select_ties(out, -dplyr::all_of(stamp))
  out
}

# The weight a kernel gives a tie at a distance from `time`, where the distance
# is in widths of the window, so that the window's far edges are at 1.
.kernel_weights <- function(u, kernel){
  u <- pmin(u, 1)
  switch(kernel,
         uniform = rep(1, length(u)),
         triangular = 1 - u,
         epanechnikov = 1 - u^2,
         gaussian = exp(-2 * u^2))
}

# The globals may record a value for each moment, the same way the ties record
# the moments they were observed at, so a network scoped to one moment carries
# that moment's globals alone. A globals table with no 'time' column holds a
# constant, which every moment shares, so it is left as it is.
.scope_globals <- function(out, time){
  globals <- as_globallist(out)
  if(is.null(globals) || !"time" %in% names(globals)) return(out)
  globals <- globals[globals$time == time, , drop = FALSE]
  # A component that holds nothing is NULL rather than an empty table, as it
  # is everywhere else a network's components are built.
  globals <- if(!nrow(globals)) NULL else {
    globals$time <- NULL
    globals
  }
  if(inherits(out, "stocnet")) out$globals <- globals else
    igraph::graph_attr(out, "globals") <- globals
  out
}

# The missing ties list the moments they were missing from the same way the
# ties list the moments they were observed at, so they are scoped the same way.
# A stocnet holds them in its missings component, and the other classes in a
# 'missings' graph attribute, which carries every moment until it is scoped.
.scope_missings <- function(out, time){
  stocnet <- inherits(out, "stocnet")
  missings <- if(stocnet) out$missings else
    if(inherits(out, "igraph") &&
       "missings" %in% igraph::graph_attr_names(out))
      igraph::graph_attr(out, "missings") else NULL
  if(is.null(missings) || !"time" %in% names(missings)) return(out)
  missings <- missings[.bare_time(missings$time) == time, , drop = FALSE]
  # A component that holds nothing is NULL rather than an empty table, as it
  # is everywhere else a network's components are built.
  if(nrow(missings)) missings$time <- NULL
  if(stocnet){
    out$missings <- if(nrow(missings)) missings else NULL
  } else if(nrow(missings)){
    igraph::graph_attr(out, "missings") <- missings
  } else out <- igraph::delete_graph_attr(out, "missings")
  out
}

# The nodes as they stood at a moment: the changes recorded up to then applied,
# the changelist dropped, and the nodes that are not in the network at that
# moment taken out with the 'active' column that said so.
.apply_changes_at <- function(.data, time){
  if(!is_changing(.data)) return(.data)
  out <- .apply_changes_upto(.data, as_changelist(.data), time)
  if("active" %in% net_node_attributes(out))
    out <- out |> filter_nodes(active) |> select_nodes(-active)
  out
}

# A moment beyond the last one a network records is the last one it records,
# for the ways of recording time whose moments are the observations themselves.
# An interval network is defined between its change points as well as at them,
# so it is not clamped: a tie can be active at a moment none begins or ends at.
.clamp_time <- function(.data, time, rule){
  if(rule == "interval") return(time)
  moments <- .time_moments(.data, changes = FALSE)
  if(is.null(moments)) return(time)
  last <- moments[length(moments)]
  if(!isTRUE(time > last)) return(time)
  snet_info("Sorry, there are not that many moments in this dataset.",
            "Reverting to the last:", last)
  last
}

# The column a network stamps its moments in.
.stamp_of <- function(.data){
  intersect(c("time", "wave", "panel"), net_tie_attributes(.data))[1]
}

# A network that re-states its ties at each moment holds, at a moment, the ties
# stamped with it. The stamp goes with them, since a network scoped to one
# moment no longer varies in time. A layer that states something holding
# throughout is carried in whichever moment is asked for.
.stamped_at <- function(.data, at){
  stamp <- .stamp_of(.data)
  if(is.na(stamp)) return(.data)
  invariant <- .invariant_layers(.data)
  layer <- intersect(c("layer", "type"), net_tie_attributes(.data))[1]
  keep <- .bare_time(tie_attribute(.data, stamp)) == at
  if(length(invariant) && !is.na(layer))
    keep <- keep | as.character(tie_attribute(.data, layer)) %in% invariant
  .keep_ties_of(.data, which(keep)) |>
    select_ties(-dplyr::all_of(stamp))
}

# A network whose ties carry the interval each lasts over holds, at a moment,
# the ties active then: begun by then and not yet ended. This is the half-open
# convention (begin <= time < end) that `network::networkDynamic` uses, so a
# tie that ends and one that begins at the same instant do not overlap. A tie
# with no end is right-censored, and active from its beginning onwards.
.active_at <- function(.data, at){
  atts <- net_tie_attributes(.data)
  begin <- .bare_time(tie_attribute(.data,
                                    intersect(c("begin", "beg", "start"), atts)[1]))
  end <- if("end" %in% atts) .bare_time(tie_attribute(.data, "end")) else
    rep(NA, length(begin))
  .keep_ties_of(.data, which(begin <= at & (is.na(end) | end > at)))
}

# Ties are kept by position, so that the moment being matched on is never
# looked up inside `filter_ties()`, whose data mask a tie attribute of the
# same name would otherwise mask.
.keep_ties_of <- function(.data, kept){
  if(inherits(.data, "stocnet")) return(keep_ties(.data, kept))
  # The vector is built before the call, since `filter_ties()` evaluates its
  # condition in a data mask where '.data' is the rlang pronoun instead.
  keep <- seq_len(as.numeric(net_ties(.data))) %in% kept
  filter_ties(.data, keep)
}


#' @rdname modif_scope
#' @param component Which component to retain.
#'   By default 1, i.e. the largest (giant) component,
#'   with 2 the second largest, and so on.
#'   Alternatively, the name of a node,
#'   in which case the component containing that node is retained.
#' @template param_connectivity
#' @examples
#'   to_component(fict_greys, 2)
#'   to_component(fict_greys, "Miranda Bailey")
#' @export
to_component <- function(.data, component = 1,
                         connectivity = c("weak", "strong")) UseMethod("to_component")

#' @export
to_component.default <- function(.data, component = 1,
                                 connectivity = c("weak", "strong")){
  as_input(.data, to_component, component = component,
           connectivity = connectivity)
}

#' @export
to_component.igraph <- function(.data, component = 1,
                                connectivity = c("weak", "strong")) {
  igraph::delete_vertices(.data,
                          !.to_component_ids(.data, component, connectivity))
}

#' @export
to_component.network <- function(.data, component = 1,
                                 connectivity = c("weak", "strong")) {
  keep <- .to_component_ids(as_igraph(.data), component, connectivity)
  network::delete.vertices(.data, which(!keep))
}

#' @export
to_component.tbl_graph <- function(.data, component = 1,
                                   connectivity = c("weak", "strong")) {
  out <- as_tidygraph(to_component(as_igraph(.data), component, connectivity))
  .name_component(out, .data, component, connectivity)
}

#' @export
to_component.stocnet <- function(.data, component = 1,
                                 connectivity = c("weak", "strong")) {
  keep <- .to_component_ids(as_igraph(.data), component, connectivity)
  .name_component(keep_nodes(.data, which(keep)), .data, component,
                  connectivity)
}

# Names the component retained and records what was left outside it. The
# criterion names the same component the name does, so that `to_giant()`,
# which delegates here for component 1, needs no entry of its own.
.name_component <- function(out, .data, component, connectivity){
  qual <- .connectivity_word(.data, connectivity)
  noun <- if(qual == "") "Component" else
    paste0(toupper(substring(qual, 1, 1)), substring(qual, 2), " component")
  prefix <- if(is.character(component))
    paste0(noun, " containing ", component, " of") else
      paste0(noun, " ", component, " of")
  criterion <- if(is.character(component))
    paste0("not in the ", tolower(noun), " containing ", component) else
      paste0("not in ", tolower(noun), " ", component)
  add_info(out, name = paste(net_name(.data, prefix = prefix))) |>
    .record_exclusion(.data, criterion, "nodes")
}

#' @export
to_component.data.frame <- function(.data, component = 1,
                                    connectivity = c("weak", "strong")) {
  as_edgelist(to_component(as_igraph(.data), component, connectivity))
}

#' @export
to_component.matrix <- function(.data, component = 1,
                                connectivity = c("weak", "strong")) {
  as_matrix(to_component(as_igraph(.data), component, connectivity))
}

# Names the sense in which a component is connected, for reporting.
# Only directed networks are qualified, since the two notions coincide
# for undirected networks, where naming either would be misleading.
.connectivity_word <- function(.data, connectivity) {
  if(!is_directed(.data)) return("")
  match.arg(connectivity, c("weak", "strong"))
}

# Identifies which nodes belong to the requested component,
# whether named by size rank or by a node it contains.
.to_component_ids <- function(.data, component, connectivity) {
  comps <- igraph::components(.data, mode = match.arg(connectivity,
                                                      c("weak", "strong")))
  if(is.character(component)) {
    if(!is_labelled(.data))
      snet_abort("{.arg component} can only name a node in a labelled network.")
    idx <- match(component, node_labels(.data))
    if(length(component) != 1 || is.na(idx))
      snet_abort("{.val {component}} is not the name of a node in this network.")
    comps$membership == comps$membership[idx]
  } else {
    if(length(component) != 1 || component < 1 || component > comps$no)
      snet_abort(paste("{.arg component} must be a single number between 1 and",
                       "{comps$no}, the number of components in this network."))
    comps$membership == order(comps$csize, decreasing = TRUE)[component]
  }
}

#' @rdname modif_scope
#' @examples
#'   to_giant(fict_greys)
#' @export
to_giant <- function(.data, connectivity = c("weak", "strong")) {
  out <- to_component(.data, component = 1, connectivity = connectivity)
  # A matrix or an edgelist has nowhere to hold a name; every other class
  # names the component the giant one rather than the first one.
  if(inherits(out, c("tbl_graph", "stocnet", "network"))) {
    qual <- .connectivity_word(.data, connectivity)
    prefix <- paste0("Giant ", if(qual == "") "" else paste0(qual, " "),
                     "component of")
    out <- add_info(out, name = paste(net_name(.data, prefix = prefix)))
  }
  out
}

#' @rdname modif_scope
#' @param ... Arguments passed on to dplyr::filter
#' @importFrom dplyr filter
#' @export
to_subgraph <- function(.data, ...) UseMethod("to_subgraph")

#' @export
to_subgraph.default <- function(.data, ...){
  as_input(.data, to_subgraph, ...)
}

#' @export
to_subgraph.tbl_graph <- function(.data, ...){
  out <- dplyr::filter(.data = .data, ..., 
                       .preserve = FALSE)
  # the conditions themselves are the exclusion criteria GRAND asks for, so
  # they are deparsed rather than summarised, and negated because they say
  # which nodes were kept where the record says which were excluded
  .record_exclusion(out, .data, paste("not", .deparse_conditions(...)),
                    "nodes")
}

#' @export
to_subgraph.stocnet <- function(.data, ...){
  if(is.null(.data$nodes) || nrow(.data$nodes) == 0) return(.data)
  with_active_context(.data, "nodes", {
    node_df <- dplyr::mutate(.data$nodes, .orig_id = dplyr::row_number())
    kept <- dplyr::filter(node_df, ...)$.orig_id
    keep_nodes(.data, kept) |>
      .record_exclusion(.data, paste("not", .deparse_conditions(...)), "nodes")
  })
}

# Renders the conditions given to a filtering function back into the text the
# user wrote, for recording which nodes or ties an exclusion kept.
.deparse_conditions <- function(...){
  conds <- vapply(as.list(substitute(list(...)))[-1],
                  function(x) paste(deparse(x), collapse = " "), character(1))
  if(length(conds) == 0) return("a filter")
  paste(conds, collapse = " & ")
}

#' @export
to_subgraph.igraph <- function(.data, ...){
  as_igraph(to_subgraph(as_tidygraph(.data), ...))
}

#' @export
to_subgraph.network <- function(.data, ...){
  as_network(to_subgraph(as_tidygraph(.data), ...))
}

#' @export
to_subgraph.data.frame <- function(.data, ...){
  as_edgelist(to_subgraph(as_tidygraph(.data), ...))
}

#' @export
to_subgraph.matrix <- function(.data, ...){
  as_matrix(to_subgraph(as_tidygraph(.data), ...))
}

#' @rdname modif_scope
#' @section `to_blockmodel()`: 
#'   Reduced graphs provide summary representations of network structures 
#'   by collapsing groups of connected nodes into single nodes
#'   while preserving the topology of the original structures.
#'   Like the other scoping functions, the reduced graph is returned in the
#'   same class as the input: a blockmodel matrix of summarised block content
#'   for matrix input, and the corresponding weighted network otherwise.
#'   Memberships are usually obtained from one of the `node_in_*()` functions
#'   in `{netrics}`.
#'
#'   A cognitive social structure (see [is_cognitive()]) holds a report of the
#'   whole network from each node, so it is first reduced to its locally
#'   aggregated structure, where a tie exists if both of its ends report it,
#'   as `to_firsthand()` does and as the `{netrics}` functions that find the
#'   memberships do.
#' @param membership A vector of partition memberships.
#'   For two-mode networks this is a single vector covering the nodes in
#'   both modes, and not one vector per mode;
#'   the blocks of each mode are established separately from it,
#'   so that the result has one row per block of the first mode and
#'   one column per block of the second.
#' @param FUN A function for summarising block content.
#'   By default `mean`.
#'   Other recommended options include `median`, `sum`,
#'   `min` or `max`.
#' @export
to_blockmodel <- function(.data, membership, FUN = mean) UseMethod("to_blockmodel")

#' @export
to_blockmodel.default <- function(.data, membership, FUN = mean){
  # A hypergraph is blocked as the two-mode network of its nodes and its
  # hyperedges, so the membership partitions both, the nodes first.
  if(.holds_hyperedges(.data)){
    size <- as.numeric(net_nodes(.data)) + as.numeric(net_ties(.data))
    if(length(membership) != size)
      snet_abort("{.arg membership} should be a single vector of length",
                 "{size}, giving the partition of the {net_nodes(.data)}",
                 "nodes and then of the {net_ties(.data)} hyperedges,",
                 "but it is of length {length(membership)}.")
    return(to_blockmodel(to_twomode(.data), membership, FUN))
  }
  as_input(.blockmodel_reports(.data), to_blockmodel, membership, FUN)
}

# A cognitive social structure holds one report of the network for each node,
# which as a matrix is an array of them, so it is blocked as its locally
# aggregated structure, as `{netrics}` reads it when finding the memberships.
.blockmodel_reports <- function(.data){
  if(!is_cognitive(.data)) return(.data)
  snet_info("Combining the perceivers' reports of this cognitive",
            "social structure into its locally aggregated structure,",
            "where a tie exists if both of its ends report it.")
  to_firsthand(.data)
}

#' @export
to_blockmodel.matrix <- function(.data, membership, FUN = mean){
  if(is_twomode(.data)){
    # The incidence matrix already has the first mode in its rows and the
    # second in its columns, so blocks are read off it directly.
    mat <- .data
    modes <- node_is_mode(.data)
    if(length(membership) != length(modes))
      snet_abort(paste("{.arg membership} should be a single vector of",
                       "length {length(modes)}, giving the partition of",
                       "the nodes in both modes,",
                       "but it is of length {length(membership)}."))
    # Each mode is recoded separately so that shared labels across the modes,
    # or labels that are not 1...k, still index the block matrix correctly.
    m1_membs <- as.factor(membership[!modes])
    m2_membs <- as.factor(membership[modes])
    x <- length(levels(m1_membs))
    y <- length(levels(m2_membs))
    out <- matrix(nrow = x, ncol = y)
    for(i in seq_len(x)) for (j in seq_len(y))
      out[i, j] <- FUN(mat[as.integer(m1_membs) == i,
                           as.integer(m2_membs) == j, drop = FALSE],
                       na.rm = TRUE)
    rownames(out) <- paste("Block", seq_len(x))
    colnames(out) <- paste("Block", seq_len(y))
  } else {
    mat <- .data
    membership <- as.numeric(as.factor(membership))
    parts <- max(membership)
    out <- matrix(nrow = parts, 
                  ncol = parts)
    for(i in seq_len(parts)) for (j in seq_len(parts))
      out[i, j] <- FUN(mat[membership == i, 
                           membership == j, drop = FALSE], 
                       na.rm = TRUE)
    rownames(out) <- paste("Block", seq_len(parts))
    colnames(out) <- paste("Block", seq_len(parts))
  }
  out[is.na(out)] <- 0
  out
}

#' @export
to_blockmodel.igraph <- function(.data, membership, FUN = mean){
  .data <- .blockmodel_reports(.data)
  as_igraph(.blockmodel_info(as_tidygraph(to_blockmodel(as_matrix(.data),
                                                        membership, FUN)),
                             .data, membership, FUN))
}

#' @export
to_blockmodel.network <- function(.data, membership, FUN = mean){
  .data <- .blockmodel_reports(.data)
  as_network(.blockmodel_info(as_tidygraph(to_blockmodel(as_matrix(.data),
                                                         membership, FUN)),
                              .data, membership, FUN))
}

# The reduced graph is built from a matrix, which holds nothing about the
# network it came from, so what that network recorded about itself is carried
# over rather than lost, and the aggregation recorded on top of it as GRAND
# item 4.5 asks.
.blockmodel_info <- function(out, .data, membership, FUN){
  .carry_info(out, .data) |>
    .record_transformation("aggregation",
                           paste0("nodes into ", length(unique(membership)),
                                  " blocks (", .fun_name(FUN), ")"))
}

#' @export
to_blockmodel.data.frame <- function(.data, membership, FUN = mean){
  as_edgelist(to_blockmodel(as_matrix(.data), membership, FUN))
}

#' @export
to_blockmodel.tbl_graph <- function(.data, membership, FUN = mean){
  .data <- .blockmodel_reports(.data)
  .blockmodel_info(as_tidygraph(to_blockmodel(as_matrix(.data), membership,
                                              FUN)),
                   .data, membership, FUN)
}

