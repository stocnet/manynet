# Manipulating ties number ####

#' Manipulating number of ties
#' @name manip_ties_num
#' @description 
#'   These functions allow users to add and delete ties:
#'   
#'   - `add_ties()` adds additional ties to network data
#'   - `delete_ties()` deletes ties from network data
#'   - `bind_ties()` appends the tie data from two networks
#'   - `filter_ties()` subsets ties based on some tie attribute-related logical statement.
#'   
#'   While `add_*()`/`delete_*()` functions operate similarly as comparable `{igraph}` functions,
#'   `filter*()`, etc work like `{tidyverse}` or `{dplyr}`-style functions.
#' @template param_data
#' @template param_dots
#' @family ties
#' @template fam_manip
#' @eval detail_avail("(add|del|bind|filter).*ties")
#' @examples
#'   other <- create_filled(4) |> mutate(name = c("A", "B", "C", "D"))
#'   mutate_ties(other, form = 1:6) |> filter_ties(form < 4)
#'   add_tie_attribute(other, "weight", c(1, 2, 2, 2, 1, 2))
NULL

#' @rdname manip_ties_num
#' @param ties The ties to add. Several forms are accepted:
#'
#'   - a single number, e.g. `3`, in which case that number of ties
#'     is added at random among those dyads not already tied
#'     (respecting whether the network is directed or two-mode)
#'   - an even vector of node names or indices, e.g. `c("Betty","Tina")`,
#'     interpreted pairwise as sender and receiver
#'   - a two-column matrix, edgelist, or data frame of node names or indices,
#'     each row of which is interpreted as a tie
#'   - an explicit tie formula in the same syntax as `create_explicit()`,
#'     e.g. `Betty -+ Tina` or `1 -+ 3` for an arc from the first to the third
#'     node, `Betty +-+ Tina` or `1 ++ 3` for both arcs, and
#'     `Betty -- Tina` or `1 -- 3` for a tie between them.
#'     Note that both ends of the tie operator must be marked with
#'     `-` or `+`, so that `1-3` remains arithmetic while `1--3` is a tie.
#'     Several ties can be added at once by wrapping them in `c()`,
#'     e.g. `c(Betty -+ Tina, Sue -+ Pam)`, and node sets can be linked
#'     using `:`, e.g. `Betty:Sue -+ Tina`.
#'     Such formulae can also be passed as one-sided formulas,
#'     e.g. `~ Betty -+ Tina`, which is useful when passing them around
#'     programmatically.
#'
#'   Note that in a directed network an undirected tie operator,
#'   like an even vector, adds a single arc from the first to the second node.
#' @param attr_list A list of attributes to be added to the new ties.
#'   Where the network is weighted but no weight is given here,
#'   the new ties are given a weight of 1.
#' @importFrom igraph add_edges
#' @examples
#' ison_adolescents |> add_ties(c("Betty","Tina"))
#' ison_adolescents |> add_ties(Betty -+ Tina)
#' ison_adolescents |> add_ties(c(Betty -+ Tina, Sue -+ Pam))
#' ison_adolescents |> add_ties(3)
#' @export
add_ties <- function(.data, ties, attr_list = NULL) UseMethod("add_ties")

#' @export
add_ties.default <- function(.data, ties, attr_list = NULL){
  ties <- interpret_ties(substitute(ties), ties, .data)
  as_input(.data, add_ties, ties = ties, attr_list = attr_list)
}

#' @export
add_ties.igraph <- function(.data, ties, attr_list = NULL){
  ties <- interpret_ties(substitute(ties), ties, .data)
  out <- igraph::add_edges(.data, edges = ties, attr = attr_list)
  # new ties would otherwise carry a missing weight,
  # which is not representable in e.g. matrix or network formats
  if("weight" %in% igraph::edge_attr_names(.data) &&
     !"weight" %in% names(attr_list)){
    wt <- igraph::edge_attr(out, "weight")
    wt[seq(igraph::ecount(.data) + 1, igraph::ecount(out))] <- 1
    out <- igraph::set_edge_attr(out, "weight", value = wt)
  }
  out
}

#' @export
add_ties.tbl_graph <- function(.data, ties, attr_list = NULL){
  ties <- interpret_ties(substitute(ties), ties, .data)
  as_tidygraph(add_ties(as_igraph(.data), ties, attr_list))
}

#' @export
add_ties.network <- function(.data, ties, attr_list = NULL){
  ties <- interpret_ties(substitute(ties), ties, .data)
  as_network(add_ties(as_igraph(.data), ties, attr_list))
}

# Interpreting the various forms in which ties can be declared.
# `expr` is the unevaluated `ties` argument and `ties` its (lazy) value,
# which is only forced where the expression is not itself tie syntax.
interpret_ties <- function(expr, ties, .data){
  if(is_tie_syntax(expr)) return(ties_from_syntax(expr, .data))
  if(inherits(ties, "formula")){
    if(length(ties) != 2)
      snet_abort("Ties should be declared as a one-sided formula, e.g. {.code ~ A -+ B}.")
    return(ties_from_syntax(ties[[2]], .data))
  }
  if(is.data.frame(ties) || is.matrix(ties)){
    if(ncol(ties) != 2)
      snet_abort("Where ties are given as a matrix or data frame, it must have two columns.")
    return(match_nodes(c(t(as.matrix(ties))), .data))
  }
  if(is.numeric(ties) && length(ties) == 1){
    if(ties < 0 || ties != round(ties))
      snet_abort("Where a single number of ties is given, it must be a non-negative integer.")
    return(sample_ties(ties, .data))
  }
  if(length(ties) %% 2 != 0)
    snet_abort(paste("Ties should be declared as an even vector of nodes,",
                     "a two-column matrix, a number of ties to add at random,",
                     "or an explicit tie formula such as {.code A -+ B}."))
  match_nodes(ties, .data)
}

# Tie syntax is a call in which at least one end of the operator joining
# two nodes is a unary `+` or `-`, e.g. `A -+ B`, `A -- B`, or `A +-+ B`.
# This keeps ordinary arithmetic such as `n - 1` unambiguous.
is_tie_syntax <- function(expr){
  if(!is.call(expr)) return(FALSE)
  op <- as.character(expr[[1]])
  if(op == "~") return(TRUE)
  if(op %in% c("c", "list") && length(expr) > 1)
    return(all(vapply(as.list(expr)[-1], is_tie_syntax, logical(1))))
  if(!op %in% c("-", "+") || length(expr) != 3) return(FALSE)
  rhs <- expr[[3]]
  is.call(rhs) && length(rhs) == 2 && as.character(rhs[[1]]) %in% c("-", "+")
}

# Each tie declaration is parsed on its own, so that the directedness of one
# does not affect the others, and then matched onto the nodes in `.data`.
ties_from_syntax <- function(expr, .data){
  if(is.call(expr) && as.character(expr[[1]]) == "~") expr <- expr[[2]]
  terms <- if(is.call(expr) && as.character(expr[[1]]) %in% c("c", "list"))
    as.list(expr)[-1] else list(expr)
  out <- lapply(terms, function(term){
    el <- as_edgelist(do.call(create_explicit, list(term)))
    if(nrow(el) == 0)
      snet_abort("No ties were declared in {.code {deparse(term)}}.")
    c(t(as.matrix(el[,1:2])))
  })
  match_nodes(unlist(out), .data)
}

# Nodes may be identified by name or by index, in either case returning
# the indices igraph expects.
match_nodes <- function(nodes, .data){
  if(is.factor(nodes)) nodes <- as.character(nodes)
  if(!is.character(nodes)) return(nodes)
  out <- match(nodes, node_names(.data))
  if(anyNA(out)){
    unmatched <- is.na(out)
    numbered <- suppressWarnings(as.integer(nodes[unmatched]))
    invalid <- is.na(numbered) | numbered < 1 | numbered > net_nodes(.data)
    if(any(invalid))
      snet_abort("Node{?s} {.val {unique(nodes[unmatched][invalid])}} {?was/were} not found in the network.")
    out[unmatched] <- numbered
  }
  out
}

# Sampling `n` ties from those dyads not already tied.
sample_ties <- function(n, .data){
  if(n == 0) return(integer(0))
  mat <- as_matrix(.data)
  if(is_twomode(.data)){
    dyads <- which(mat == 0, arr.ind = TRUE)
    dyads[,2] <- dyads[,2] + nrow(mat)
  } else {
    dyads <- which(mat == 0 & !diag(TRUE, nrow(mat)), arr.ind = TRUE)
    if(!is_directed(.data)) dyads <- dyads[dyads[,1] < dyads[,2], , drop = FALSE]
  }
  if(nrow(dyads) < n)
    snet_abort(paste("There {cli::qty(nrow(dyads))} {?is/are} only",
                     "{nrow(dyads)} dyad{?s} in the network not already tied,",
                     "so {n} tie{?s} cannot be added."))
  dyads <- dyads[sample(nrow(dyads), n), , drop = FALSE]
  c(t(dyads))
}

#' @rdname manip_ties_num
#' @importFrom igraph delete_edges
#' @examples
#' delete_ties(ison_adolescents, 3)
#' delete_ties(ison_adolescents, "Alice|Sue")
#' @export
delete_ties <- function(.data, ties) UseMethod("delete_ties")

# Rebuilds a stocnet retaining only the rows of the ties table given by `kept`,
# the counterpart of `keep_nodes()` for the functions that drop ties. The nodes
# are untouched, since a node with no tie left is still a node of the network.
keep_ties <- function(.data, kept){
  if(is.null(.data$ties) || nrow(.data$ties) == 0) return(.data)
  out <- .data
  out$ties <- .data$ties[kept, , drop = FALSE]
  out
}

#' @export
delete_ties.default <- function(.data, ties){
  as_input(.data, delete_ties, ties = ties)
}

#' @export
delete_ties.stocnet <- function(.data, ties){
  # The ties of a hypergraph are its hyperedges, which another class holds
  # as nodes, so they are counted and deleted here and not there.
  if(is_hypergraph(.data))
    return(keep_ties(.data, setdiff(seq_len(nrow(.data$ties)), ties)))
  # called directly, since `as_input()` would pick this method again
  as_stocnet(delete_ties(as_igraph(.data), ties))
}

#' @export
delete_ties.igraph <- function(.data, ties){
  igraph::delete_edges(.data, edges = ties)
}

#' @export
delete_ties.tbl_graph <- function(.data, ties){
  as_tidygraph(igraph::delete_edges(.data, edges = ties))
}

#' @export
delete_ties.network <- function(.data, ties){
  as_network(igraph::delete_edges(as_igraph(.data), edges = ties))
}

#' @rdname manip_ties_num
#' @importFrom tidygraph bind_edges
#' @export
bind_ties <- function(.data, ...) UseMethod("bind_ties")

#' @export
bind_ties.default <- function(.data, ...){
  as_input(.data, bind_ties, ...)
}

#' @export
bind_ties.tbl_graph <- function(.data, ...){
  toAdd <- as_edgelist(...)
  tidygraph::bind_edges(.data, toAdd) |> 
    arrange_ties(from, to)
}

#' @export
bind_ties.stocnet <- function(.data, ...){
  out <- .data
  toAdd <- as_edgelist(...)
  
  # Track whether these are incremental changes rather than a full replacement
  was_increment <- "increment" %in% names(toAdd)
  was_replacement <- "replace" %in% names(toAdd)
  
  # Rename to stocnet conventions, following the same aliases recognised
  # by validate_ties()
  rename_map <- c(sender = "from", source = "from", ego = "from",
                  receiver = "to", target = "to", alter = "to",
                  increment = "weight", value = "weight", replace = "weight",
                  strength = "weight", val = "weight", sign = "weight",
                  type = "layer", plex = "layer", tie = "layer",
                  wave = "time", period = "time", date = "time",
                  begin = "time", end = "time")
  for(old in names(rename_map)){
    new <- rename_map[[old]]
    if(old %in% names(toAdd) && !(new %in% names(toAdd)))
      names(toAdd)[names(toAdd) == old] <- new
  }
  
  if(!all(c("from", "to") %in% names(toAdd)))
    snet_abort(paste("The data to bind must identify the sender and",
                     "receiver of each tie (e.g. as 'from'/'to',",
                     "'sender'/'receiver', etc.)."))
  
  ## Map labelled endpoints onto .data's existing node indexing -----------
  if(is.character(toAdd$from) || is.character(toAdd$to)){
    if(is.null(out$nodes) || !"label" %in% names(out$nodes))
      snet_abort(paste("Cannot match labelled ties to a network",
                       "without node labels."))
    new_from <- match(toAdd$from, out$nodes$label)
    new_to   <- match(toAdd$to,   out$nodes$label)
    if(anyNA(new_from) || anyNA(new_to))
      snet_warn(paste("Some labels in the data to bind do not match node",
                      "labels in '.data'; these ties will have missing",
                      "endpoints."))
    toAdd$from <- new_from
    toAdd$to   <- new_to
  }
  # The reporter and the target of a tie are matched the same way.
  for(col in intersect(c("by", "about"), names(toAdd))){
    if(is.character(toAdd[[col]]) && any(!is.na(toAdd[[col]])) &&
       is.null(out$nodes[["label"]]))
      snet_abort(paste("Cannot match labelled ties to a network",
                       "without node labels."))
    if(is.character(toAdd[[col]]) && !is.null(out$nodes[["label"]])){
      idx <- match(toAdd[[col]], out$nodes$label)
      if(any(!is.na(toAdd[[col]]) & is.na(idx)))
        snet_warn(paste("Some labels in the data to bind do not match node",
                        "labels in '.data'; these ties will have a missing",
                        "'{col}'."))
      toAdd[[col]] <- idx
    }
    toAdd[[col]] <- as.integer(toAdd[[col]])
  }
  toAdd$from <- as.integer(toAdd$from)
  toAdd$to   <- as.integer(toAdd$to)
  
  ## If .data is single-layer with a 'layer' column, tag the new ties -----
  if("layer" %in% names(out$ties) && !"layer" %in% names(toAdd) &&
     length(out$info$layers) == 1)
    toAdd$layer <- out$info$layers
  
  ## Align 'time' column type if .data$ties$time is currently all-NA logical
  if("time" %in% names(toAdd) && "time" %in% names(out$ties) &&
     is.logical(out$ties$time) && all(is.na(out$ties$time)) &&
     !is.logical(toAdd$time)){
    out$ties$time <- rep(toAdd$time[NA_integer_], nrow(out$ties))
  }
  
  ## Bind, ordering columns as in .data$ties (new columns appended after) -
  out$ties <- dplyr::bind_rows(out$ties, toAdd)
  col_order <- union(names(.data$ties), names(out$ties))
  out$ties <- out$ties[, col_order]
  
  out <- arrange_ties(out, from, to)
  
  ## Record update behaviour for the relevant layer -----------
  if(was_increment || was_replacement){
    updateyo <- if(was_increment) "increment" else "replace"
    layers <- out$info$layers
    if(is.null(layers) && "layer" %in% names(out$ties))
      layers <- unique(stats::na.omit(out$ties$layer))
    if(length(layers) == 1){
      ly <- layers
      if(is.null(out$info[[ly]])) out$info[[ly]] <- list()
      out$info[[ly]]$update <- updateyo
      upd <- out$info$update
      if(is.null(upd)) upd <- stats::setNames(updateyo, ly)
      else upd[ly] <- updateyo
      out$info$update <- upd
    } else {
      out$info$update <- updateyo
    }
  }
  
  out
}

#' @rdname manip_ties_num 
#' @importFrom dplyr filter
#' @export
filter_ties <- function(.data, ...) UseMethod("filter_ties")

#' @export
filter_ties.default <- function(.data, ...){
  as_input(.data, filter_ties, ...)
}

#' @export
filter_ties.igraph <- function(.data, ...){
  as_tidygraph(.data) |> tidygraph::activate(edges) |> 
    tidygraph::filter(...) |> 
    tidygraph::activate(nodes) |> 
    as_igraph()
}

#' @export
filter_ties.tbl_graph <- function(.data, ...){
  .data |> tidygraph::activate(edges) |> 
    dplyr::filter(...) |> 
    tidygraph::activate(nodes)
}

#' @export
filter_ties.stocnet <- function(.data, ...){
  with_active_context(.data, "edges", {
    if (is.null(.data$ties) || nrow(.data$ties) == 0) return(.data)
    out <- .data
    out$ties <- out$ties |> dplyr::filter(...)
    out
  })
}

# Manipulating ties attributes ####

#' Manipulating tie attributes
#' @name manip_ties_attr
#' @description 
#'   These functions allow users to add and delete tie attributes:
#'   
#'   - `add_tie_attribute()` and `mutate_ties()` offer ways to add
#'   a vector of values to a network as a tie attribute.
#'   - `delete_tie_attribute()` offers an `{igraph}`-style way to remove one or more named tie attributes.
#'   - `rename_ties()` renames tie attributes.
#'   - `join_ties()` merges ties from two networks,
#'   adding a tie attribute identifying the newly added ties.
#'
#'   Note that while `add_*()`/`delete_*()` functions operate similarly as comparable `{igraph}` functions,
#'   `mutate*()`, `bind*()`, etc work like `{tidyverse}` or `{dplyr}`-style functions.
#'   A tie attribute can equally be deleted the `{tidyverse}` way by assigning it `NULL`
#'   in `mutate_ties()`.
#' @template param_data
#' @template param_dots
#' @template param_attr
#' @template param_vect
#' @template param_obj2
#' @family ties
#' @template fam_manip
#' @eval detail_avail("(add|delete)_tie_attrib|(mutate|rename|arrange|join|select|summarise).*ties")
#' @examples
#'   other <- create_filled(4) |> mutate(name = c("A", "B", "C", "D"))
#'   mutate_ties(other, form = 1:6) |> filter_ties(form < 4)
#'   add_tie_attribute(other, "weight", c(1, 2, 2, 2, 1, 2))
NULL

#' @rdname manip_ties_attr
#' @importFrom igraph edge_attr delete_edge_attr set_edge_attr
#' @export
add_tie_attribute <- function(.data, attr_name, vector) UseMethod("add_tie_attribute")

#' @export
add_tie_attribute.default <- function(.data, attr_name, vector){
  as_input(.data, add_tie_attribute, attr_name = attr_name, vector = vector)
}

#' @export
add_tie_attribute.stocnet <- function(.data, attr_name, vector){
  # as for `delete_ties()`, the ties of a hypergraph are counted here
  if(!is_hypergraph(.data))
    return(as_stocnet(add_tie_attribute(as_igraph(.data), attr_name, vector)))
  if(!length(vector) %in% c(1, nrow(.data$ties)))
    snet_abort("{.arg vector} must hold one value, or one for each of the",
               "{nrow(.data$ties)} ties, not {length(vector)}.")
  out <- .data
  out$ties[[attr_name]] <- vector
  validate_stocnet(out)
}

#' @export
add_tie_attribute.igraph <- function(.data, attr_name, vector){
  out <- .data
  igraph::edge_attr(out, name = attr_name) <- vector
  out
}

#' @export
add_tie_attribute.data.frame <- function(.data, attr_name, vector){
  is_edgelist(.data) || snet_abort("Not an edgelist")
  dplyr::mutate(.data, !!!stats::setNames(list(vector), attr_name))
}

#' @rdname manip_ties_attr
#' @importFrom igraph delete_edge_attr edge_attr_names
#' @export
delete_tie_attribute <- function(.data, attr_name) UseMethod("delete_tie_attribute")

#' @export
delete_tie_attribute.default <- function(.data, attr_name){
  as_input(.data, delete_tie_attribute, attr_name = attr_name)
}

#' @export
delete_tie_attribute.igraph <- function(.data, attr_name){
  out <- .data
  for(a in attr_name){
    if(a %in% igraph::edge_attr_names(out)){
      out <- igraph::delete_edge_attr(out, a)
    } else snet_warn("There is no tie attribute '{a}' to delete.")
  }
  out
}

#' @export
delete_tie_attribute.data.frame <- function(.data, attr_name){
  is_edgelist(.data) || snet_abort("Not an edgelist")
  dplyr::select(.data, -dplyr::any_of(attr_name))
}

#' @rdname manip_ties_attr
#' @importFrom tidygraph activate
#' @export
mutate_ties <- function(.data, ...) UseMethod("mutate_ties")

#' @export
mutate_ties.default <- function(.data, ...){
  as_input(.data, mutate_ties, ...)
}

#' @export
mutate_ties.tbl_graph <- function(.data, ...){
  out <- .data
  out |> tidygraph::activate(edges) |> mutate(...) |> activate(nodes)
}

#' @export
mutate_ties.stocnet <- function(.data, ...){
  with_active_context(.data, "edges", {
    if (is.null(.data$ties) || nrow(.data$ties) == 0) return(.data)
    out <- .data
    out$ties <- out$ties |> 
      dplyr::mutate(...)
    out
  })
}

#' @rdname manip_ties_attr
#' @importFrom dplyr rename
#' @export
rename_ties <- function(.data, ...) UseMethod("rename_ties")

#' @export
rename_ties.default <- function(.data, ...){
  as_input(.data, rename_ties, ...)
}

#' @export
rename_ties.tbl_graph <- function(.data, ...){
  out <- .data
  out |> tidygraph::activate(edges) |> dplyr::rename(...) |> activate(nodes)
}

#' @export
rename_ties.data.frame <- function(.data, ...){
  out <- .data
  if(...length() == 0){
    aka <- list(
      from   = c("sender", "ego", "source", "caller"),
      to     = c("recipient", "receiver", "alter", "target", "callee"),
      # 'time' is the moment a tie is recorded at, in every class. 'wave' is
      # the name an 'mnet' gives it, and 'panel' a name no dataset uses.
      time   = c("wave", "panel"),
      weight = c("value", "strength", "increment", "replace", "sign")
    )
    
    current_names <- names(out)
    rename_map <- character()
    
    for(expected in names(aka)){
      if(!expected %in% current_names){
        match <- intersect(aka[[expected]], current_names)
        if(length(match) > 0){
          rename_map[expected] <- match[1]  # take the first match if multiple
        }
      }
    }
    
    if(length(rename_map) > 0){
      snet_minor_info("Renaming tie attributes to stocnet conventions:",
                      "{paste(rename_map, '->', names(rename_map), collapse = ', ')}")
      out <- out |> dplyr::rename(dplyr::any_of(rename_map))
    }
  } else out <- out |> dplyr::rename(...)
  out
}

#' @export
rename_ties.stocnet <- function(.data, ...){
  out <- .data
  # An 'increment' or 'replace' column says how each row relates to the row
  # before it, and renaming it to 'weight' is what would otherwise lose that.
  # The network records it as `info$update` instead, where it is not already
  # recorded, before the column is renamed.
  if(...length() == 0 && is.null(as_infolist(out)$update)){
    update <- intersect(c("increment", "replace"), names(out$ties))
    if(length(update)) out <- mutate_info(out, update = update[1])
  }
  out$ties <- rename_ties.data.frame(out$ties, ...)
  out
}

#' @rdname manip_ties_attr
#' @importFrom dplyr arrange
#' @export
arrange_ties <- function(.data, ...) UseMethod("arrange_ties")

#' @export
arrange_ties.default <- function(.data, ...){
  as_input(.data, arrange_ties, ...)
}

#' @export
arrange_ties.tbl_graph <- function(.data, ...){
  out <- .data
  out |> tidygraph::activate(edges) |> dplyr::arrange(...) |> activate(nodes)
}

#' @export
arrange_ties.stocnet <- function(.data, ...){
  out <- .data
  if(...length() == 0){
    default_cols <- intersect(c("from", "to", "by", "time"), names(out$ties))
    out$ties <- out$ties |> dplyr::arrange(dplyr::across(dplyr::all_of(default_cols)))
  } else {
    out$ties <- out$ties |> dplyr::arrange(...)
  }
  out
}

#' @rdname manip_ties_attr 
#' @importFrom igraph add_edges set_edge_attr E
#' @importFrom dplyr mutate summarise across group_by everything ungroup
#' @export
join_ties <- function(.data, object2, attr_name) UseMethod("join_ties")

#' @export
join_ties.default <- function(.data, object2, attr_name) {
  el <- c(t(as.matrix(as_edgelist(object2))))
  obj <- as_tidygraph(.data) |> 
    tidygraph::activate(edges)
  if(ncol(as.data.frame(obj)) < 3){
    obj <- obj |> igraph::set_edge_attr("orig", value = 1)
  } 
  out <- igraph::add_edges(as_igraph(obj),
                           el, object2 = 1) |> 
    as_tidygraph()
  if(!missing(attr_name)){
    out <- igraph::set_edge_attr(out, attr_name,
                                 value = igraph::E(out)$object2) |>
      select_ties(-object2)
  }
  edges <- out |>
    tidygraph::activate(edges) |>
    as.data.frame() |> 
    dplyr::group_by(from, to) |>
    dplyr::summarise(dplyr::across(dplyr::everything(), 
                                   function(x){
                                     out <- suppressWarnings(max(x, na.rm = TRUE))
                                     if(is.infinite(out)){
                                       if(is.numeric(out)) out <- 0 else 
                                         out <- NA
                                     }
                                     out
                                   }), 
                     .groups = "keep") |> dplyr::ungroup()
  nodes <- out |> tidygraph::activate(nodes) |> as.data.frame()
  tidygraph::tbl_graph(nodes, edges,
                       directed = is_directed(.data))
}

# A stocnet holds the ties of another relation as a layer of their own, so that
# their values and their moments stay with them, as a dyadic covariate needs.
#' @export
join_ties.stocnet <- function(.data, object2, attr_name) {
  if(missing(attr_name)){
    arg <- substitute(object2)
    if(!is.name(arg))
      snet_abort("Please name the layer that these ties become with {.arg attr_name}.")
    attr_name <- as.character(arg)
  }
  if(!is.character(attr_name) || length(attr_name) != 1 || is.na(attr_name))
    snet_abort("{.arg attr_name} must be one name for the new layer.")
  # An array of slices over the same nodes is read as waves, as the slices of a
  # varying dyadic covariate are.
  new <- if(is.array(object2) && length(dim(object2)) == 3)
    as_stocnet(object2, over = "time") else as_stocnet(object2)
  if(attr_name %in% .get_layers(.data, character(0)))
    snet_abort("The network already has a layer called {.val {attr_name}}.")
  # The new ties become one layer, named `attr_name`, so a layer they already
  # have takes that name, and ties of several layers are refused.
  if(!is.null(new$ties[["layer"]])){
    had <- unique(stats::na.omit(as.character(new$ties$layer)))
    if(length(had) > 1)
      snet_abort(c("These ties hold {length(had)} layers, but {.fn join_ties} adds one.",
                   i = "Choose one first, for example with {.fn to_layer}."))
    new$ties$layer <- NULL
    new$info$layers <- NULL
    for(field in c("directed", "observation", "update"))
      if(!is.null(new$info[[field]])) new$info[[field]] <- unname(new$info[[field]])[1]
  }
  # The new ties are on the nodes of the network, so they are matched by label
  # where both have labels, and by position otherwise.
  if(!(is_labelled(.data) && is_labelled(new))){
    if(as.numeric(net_nodes(new)) != as.numeric(net_nodes(.data)))
      snet_abort(c("These ties are on {net_nodes(new)} nodes, but the network has {net_nodes(.data)}.",
                   i = "Label the nodes of both to match them by name."))
    new$nodes$label <- if(is_labelled(.data)) .data$nodes$label else NULL
  }
  # Where the network has no layers yet, its ties are named after the network.
  base <- substitute(.data)
  base <- if(is.name(base)) as.character(base) else
    .data$info$name %||% "ties"
  if(identical(base, attr_name)) base <- "ties"
  out <- from_layers(stats::setNames(list(.data, new), c(base, attr_name)))
  # A layer without values holds ties of weight one, and not of unknown weight,
  # once another layer brings a 'weight' column in.
  if(!is.null(out$ties[["weight"]])){
    valued <- c(if(!is.null(.data$ties[["weight"]])) .get_layers(.data, base),
                if(!is.null(new$ties[["weight"]])) attr_name)
    fill <- is.na(out$ties$weight) & !(out$ties$layer %in% valued)
    out$ties$weight[fill] <- 1
  }
  out
}

#' @rdname manip_ties_attr
#' @importFrom dplyr select
#' @export
select_ties <- function(.data, ...) UseMethod("select_ties")

#' @export
select_ties.default <- function(.data, ...){
  as_input(.data, select_ties, ...)
}

#' @export
select_ties.tbl_graph <- function(.data, ...){
  out <- .data
  out |> tidygraph::activate(edges) |> dplyr::select(...) |> activate(nodes)
}

#' @export
select_ties.data.frame <- function(.data, ...){
  out <- .data
  if(...length() == 0){
    out <- dplyr::select(out, dplyr::any_of(c("from","to","by", "layer", "time","weight")),
                         dplyr::everything())
  } else out <- dplyr::select(out, ...)
  out
}

#' @export
select_ties.stocnet <- function(.data, ...){
  out <- .data
  sel <- select_ties.data.frame(out$ties, ...)
  # the ties table always retains its from/to columns, as tidygraph does
  ft <- setdiff(intersect(c("from","to"), names(.data$ties)), names(sel))
  if(length(ft) > 0)
    sel <- dplyr::bind_cols(.data$ties[, ft, drop = FALSE], sel)
  out$ties <- dplyr::select(sel, dplyr::any_of(c("from","to")),
                            dplyr::everything())
  out
}

#' @rdname manip_ties_attr
#' @importFrom dplyr summarise
#' @export
summarise_ties <- function(.data, ...) UseMethod("summarise_ties")

#' @export
summarise_ties.default <- function(.data, ...){
  as_input(.data, summarise_ties, ...)
}

#' @export
summarise_ties.tbl_graph <- function(.data, ...){
  ties <- .summarise_tie_table(
    tibble::as_tibble(tidygraph::activate(.data, "edges")),
    is_directed(.data), is_twomode(.data), ...)
  # The nodes are kept as they are, also the nodes with no tie, so that the
  # ties still index the same nodes.
  out <- tidygraph::activate(.data, "edges") |>
    dplyr::filter(FALSE) |>
    dplyr::select(from, to) |>
    tidygraph::bind_edges(ties) |>
    tidygraph::activate("nodes")
  out
}

#' @export
summarise_ties.stocnet <- function(.data, ...){
  .data$ties <- .summarise_tie_table(.data$ties, is_directed(.data),
                                     is_twomode(.data), ...)
  .data
}

# Summarises the ties of each pair of nodes. An undirected one-mode tie is
# the same pair in either order. One summary column is named 'weight'.
.summarise_tie_table <- function(ties, directed, twomode, ...){
  if(!directed && !twomode){
    lo <- pmin(ties$from, ties$to)
    ties$to <- pmax(ties$from, ties$to)
    ties$from <- lo
  }
  out <- dplyr::summarise(ties, ..., .by = c("from", "to"))
  if(ncol(out) == 3) names(out)[3] <- "weight"
  out
}

