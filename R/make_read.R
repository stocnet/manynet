# Read ####
# nocov start
#' Making networks from external files
#'
#' @description 
#'   Researchers regularly need to work with a variety of external data formats.
#'   The following functions enable importing from some common external file 
#'   formats into objects that `{manynet}` and other graph/network packages in R 
#'   can work with:
#' 
#'   - `read_matrix()` imports adjacency matrices from Excel/csv files.
#'   - `read_edgelist()` imports edgelists from Excel/csv files.
#'   - `read_nodelist()` imports nodelists from Excel/csv files.
#'   - `read_pajek()` imports Pajek (.net or .paj) files.
#'   - `read_ucinet()` imports UCINET files from the header (.##h).
#'   - `read_dynetml()` imports DyNetML interchange format for rich social network data.
#'   - `read_graphml()` imports GraphML files,
#'   including those exported by Network Canvas.
#'   - `read_gml()` imports GML files.
#'   - `read_gdf()` imports GDF files.
#'   - `read_gexf()` imports GEXF files, such as those exported by Gephi.
#'   - `read_hif()` imports Hypergraph Interchange Format (HIF) files.
#'   - `read_geojson()` imports the lines of a GeoJSON file,
#'   such as roads, rivers, or routes, as a spatial network.
#' @param file A character string with the system path to the file to import.
#'   If left unspecified, an OS-specific file picker is opened to help users select it.
#'   Note that in `read_ucinet()` the file path should be to the header file (.##h),
#'   if it exists and that it is currently not possible to import multiple
#'   networks from a single UCINET file. Please convert these one by one.
#' @param sv Allows users to specify whether their csv file is
#'   `"comma"` (English, the default) or `"semi-colon"` (European) separated.
#' @param ... Additional parameters passed to the read/write function.
#' @return `read_edgelist()` and `read_nodelist()` import a list rather than a
#'   network, so they return a tibble,
#'   which can then be coerced or combined into a network from there.
#'
#'   Every other `read_*()` function returns a stocnet object (see
#'   [make_stocnet()]).
#'   This is the class that holds the most of what a file can contain,
#'   such as the network's metadata, more than two modes, several layers,
#'   and the times at which nodes and ties are present.
#'   Note that a network can be coerced into any other format
#'   with `{manynet}`'s `as_` methods.
#' @family makes
#' @details There are a number of repositories for network data
#'   that hold various datasets in different formats. See for example:
#'
#'   - [networkdata](https://schochastics.github.io/networkdata/)
#'   - [GML datasets](http://www-personal.umich.edu/~mejn/netdata/)
#'   - [SNAP Stanford Large Network Dataset Collection](http://snap.stanford.edu/data/)
#'   - [Colorado Index of Complex Networks](https://icon.colorado.edu)
#'
#'   Please let us know if you identify any further repositories
#'   of social or political networks and we would be happy to add them here.
#'
#'   The `_ucinet` functions only work with relatively recent UCINET
#'   file formats, e.g. type 6406 files.
#'   To import earlier UCINET file types, you will need to update them first.
#'   To import multiple matrices packed into a single UCINET file,
#'   you will need to unpack them and convert them one by one.
#'   
#'   `read_graphml()` reads the file itself rather than relying on igraph,
#'   so that keys declared `for="all"` and files holding more than one graph
#'   are read rather than quietly discarded.
#'   Where several graphs are present, they are combined into a single network
#'   and distinguished by a 'graph' node attribute.
#'
#'   Network Canvas exports are recognised by their namespace and read
#'   accordingly.
#'   Each interview session is exported as a separate graph, so the sessions are
#'   combined into one network in which each session is a component.
#'   Since ego is recorded at the level of the graph rather than as a node,
#'   and ego-alter ties are left implicit,
#'   ego is added as a node with ties to each of its alters,
#'   and every tie records the ego that reported it in a 'by' column,
#'   making the result an egocentric network (see [is_egocentric()]).
#'   It is not a cognitive social structure, since each ego reports on alters
#'   of its own rather than on one roster of nodes (see [is_cognitive()]).
#'   Use `ego = FALSE` to keep just the alters and the ties between them.
#'   Note that node types are reported in a character 'nodeset' column rather
#'   than a logical 'type' column, because ego networks are not two-mode:
#'   ties within a nodeset are exactly what is collected.
#'   Note too that, since alters are particular to a session,
#'   the sessions share no nodes, so `as_matrix()` on such a network returns a
#'   large and very sparse three-dimensional array.
#'
#'   `read_gexf()` reads the node and tie attributes declared in the file,
#'   as well as the visualisation elements Gephi adds,
#'   so that positions are available as 'x' and 'y' node attributes,
#'   and sizes and colours as 'size' and 'color'.
#'   Nodes are named from their labels where the file gives them,
#'   since node ids are required by the format and so are an export artefact.
#'   Dynamic files are read with their 'start' and 'end' times,
#'   which makes the result a dynamic network (see [is_dynamic()]).
#'   Where a directed network contains ties declared undirected or mutual,
#'   those ties are reciprocated, since a network is directed or not as a whole.
#'
#'   `read_hif()` reads a file in the Hypergraph Interchange Format
#'   (Coll et al. 2025), a JSON format that hypergraph libraries such as
#'   HyperNetX, XGI, Hypergraphx, and SimpleHypergraphs.jl share.
#'   It returns a 'stocnet' object that holds each hyperedge as a tie among
#'   its nodes (see the Hypergraphs section of [make_stocnet()]).
#'   The weights and attributes of the nodes and of the hyperedges become
#'   their attributes,
#'   and those of each node's membership of a hyperedge are kept with it,
#'   as is the side of a directed hyperedge that the node is on:
#'   its 'tail' is read as 'from' and its 'head' as 'to'.
#'   The metadata become the information about the network,
#'   and a file that says it holds an abstract simplicial complex
#'   is marked as one.
#'   An attribute that holds more than a single value is kept as the JSON
#'   that records it.
#'
#'   `read_geojson()` reads each line in the file as a tie between its two ends,
#'   and each place where the ends of lines meet as a node.
#'   The positions of the nodes are held as 'x' and 'y' node attributes,
#'   and 'z' where the file gives elevations,
#'   in whatever coordinate reference system the file declares,
#'   which makes the result a spatial network (see [is_spatial()]).
#'   The properties of a line become the attributes of its tie,
#'   together with a 'length' that is measured along the line,
#'   unless the file gives the lines a 'length' of its own:
#'   in metres where the coordinates are longitudes and latitudes,
#'   or those of a Mercator projection (EPSG:3395 or EPSG:3857),
#'   and otherwise in the units of the coordinates.
#'   The shape of the line itself is not retained.
#'   Any points in the file describe the nodes at their positions,
#'   so that their properties, such as names, become node attributes,
#'   and a point that no line ends at is read as an isolate.
#'   Lines are often divided where nothing meets them,
#'   say where the surface or the name of a road changes,
#'   and so by default the ties that meet at such a node are joined,
#'   unless a point describes that node.
#'   A joined tie records the number of 'segments' it joins,
#'   and its 'length' is the sum of theirs.
#'   A length is a distance and not a weight (see [tie_lengths()]),
#'   so the network is weighted only where the file gives its lines a 'weight'.
#'   Measures of shortest paths read the lengths as they are.
#'   Its other numeric attributes are their means, weighted by their lengths,
#'   which is not what is wanted of an attribute that is itself a total.
#'   Where its segments differ on any other attribute,
#'   each of their values is given, separated by semi-colons.
#'   Lines that share the same two ends are kept as separate ties,
#'   since they are different routes between the same places.
#' @source
#' `read_ucinet()` kindly supplied by Christian Steglich,
#' constructed on 18 June 2015.
#' @importFrom utils read.csv read.csv2 read.table
#' @name make_read
#' @seealso [as]
NULL

#' @rdname make_read 
#' @export
read_matrix <- function(file = file.choose(),
                        sv = c("comma", "semi-colon"),
                        ...) {
  if(missing(file)) cli::cli_alert_success("Executing: read_matrix('{file}')")
  sv <- match.arg(sv)
  if(!grepl("\\.csv$|\\.xlsx$|\\.xls$", file)) file <- paste0(file, ".csv")
  if (grepl("csv$", file)) {
    if (sv == "comma") {
      out <- read.csv(file, ...) # For US
    } else {
      out <- read.csv2(file, ...) # For EU
    }
  } else if (grepl("xlsx$|xls$", file)) {
    snet_requires("readxl")
    out <- readxl::read_excel(file, ...)
  }
  if((dim(out)[1]+1) == dim(out)[2])
    out <- out[,-1]
  if(!is.null(colnames(out)) & 
     all(colnames(out) == paste0("X",seq_along(colnames(out)))))
    colnames(out) <- NULL
  if(!is.null(colnames(out)) & is.null(rownames(out)) &
     dim(out)[1] == dim(out)[2])
    rownames(out) <- colnames(out)
  out <- as.matrix(out)
  if(is.null(rownames(out)) && colnames(out)[1] == "V1") colnames(out) <- NULL
  as_stocnet(out)
}

#' @rdname make_read 
#' @export
read_edgelist <- function(file = file.choose(),
                          sv = c("comma", "semi-colon"),
                          ...) {
  if(missing(file)) cli::cli_alert_success("Executing: read_edgelist('{file}')")
  sv <- match.arg(sv)
  if(!grepl("\\.csv$|\\.xlsx$|\\.xls$", file)) file <- paste0(file, ".csv")
  if (grepl("csv$", file)) {
    if (sv == "comma") {
      out <- read.csv(file, header = TRUE, ...) # For US
    } else {
      out <- read.csv2(file, header = TRUE, ...) # For EU
    }
  } else if (grepl("xlsx$|xls$", file)) {
    snet_requires("readxl")
    out <- readxl::read_excel(file, ...)
  }
  out
}

#' @rdname make_read
#' @export
read_nodelist <- function(file = file.choose(),
                          sv = c("comma", "semi-colon"),
                          ...) {
  if(missing(file)) cli::cli_alert_success("Executing: read_nodelist('{file}')")
  sv <- match.arg(sv)
  if(!grepl("\\.csv$|\\.xlsx$|\\.xls$", file)) file <- paste0(file, ".csv")
  if (grepl("csv$", file)) {
    if (sv == "comma") {
      out <- read.csv(file, header = TRUE, ...) # For US
    } else {
      out <- read.csv2(file, header = TRUE, ...) # For EU
    }
  } else if (grepl("xlsx$|xls$", file)) {
    snet_requires("readxl")
    out <- readxl::read_excel(file, ...)
  }
  out
}

#' @rdname make_read
#' @param ties A character string indicating the ties/network,
#'   where the data contains several.
#' @importFrom network read.paj
#' @importFrom utils read.delim
#' @export
read_pajek <- function(file = file.choose(), 
                       ties = NULL,
                       ...) {
  if(missing(file)) cli::cli_alert_success("Executing: read_pajek('{file}')")
  # Pajek names a network file '.net' and a project of several '.paj',
  # so a path without either is tried with each.
  if(!file.exists(file) && !grepl("\\.(net|paj)$", file, ignore.case = TRUE))
    for(ext in c(".net", ".paj"))
      if(file.exists(paste0(file, ext))) { file <- paste0(file, ext); break }
  # A file that holds one network as lists of vertices, arcs, and edges, as
  # `write_pajek()` writes, is read here. `network::read.paj()` takes the
  # vertex names of a file without labels from its ties, which repeat.
  lines <- readLines(file, warn = FALSE)
  if(.pajek_is_simple(lines)) return(.pajek_read_simple(lines))
  paj <- network::read.paj(file, ...)
  if(!is.network(paj)){
    if(is.null(ties)) 
      snet_abort(paste("This file contains multiple networks/ties.",
                 "Please choose a set of ties for the imported network among:\n",
                 paste0("- '", names(paj$networks), "'", collapse = "\n "),
                 "\n by adding the name as a character string to the `ties = ` argument"))
    out <- paj[[1]][[ties]]
    if("partitions" %in% names(paj)){
      for(x in names(paj$partitions)){
        out <- igraph::set_vertex_attr(out, name = gsub(".clu","",x),
                                       value = paj$partitions[,x])
      }
    }
    out <- as_tidygraph(out)
  } else {
    out <- as_tidygraph(paj)
  }
  # if(grepl("Partition", utils::read.delim(file))){
  #   clus <- strsplit(paste(utils::read.delim(file)), "\\*")[[1]]
  #   clus <- clus[grepl("^Vertices|^Partition", clus)][-1]
  #   if(length(clus) %% 2 != 0) snet_abort("Unexpected .pajek file structure.")
  #   namo <- clus[c(TRUE, FALSE)]
  #   attr <- clus[c(FALSE, TRUE)]
  #   for (i in seq_len(namo)){
  #     vct <- strsplit(attr[i], ",")[[1]][-1]
  #     vct <- gsub("\"", "", vct)
  #     vct <- gsub(" ", "", vct, fixed = TRUE)
  #     vct <- vct[!grepl("^$", vct)]
  #     if(all(grepl("^-?[0-9.]+$", vct))) vct <- as.numeric(vct)
  #     out <- set_vertex_attr(out, name = strsplit(namo[i], " |\\.")[[1]][2],
  #                            value = vct)
  #   }
  # }
  as_stocnet(out)
}

#' @rdname make_read
#' @export
read_ucinet <- function(file = file.choose()) {
  if(missing(file)) cli::cli_alert_success("Executing: read_ucinet('{file}')")
  # Some basic checks of the input file
  # Check if the file is a UCINET header file
  if(!grepl("\\.##h$", file)) file <- paste0(file, ".##h")
  if (!grepl("\\.##h$", file)) {
    snet_abort("Please select the UCINET header file with the
                                  '.##h' extension.")
  } # Continue if header file is selected
  # Check whether there is a data file to be imported in the same folder as the
  # hearder file.
  if (!(file.exists(sub("h$", "d", file)))) snet_abort("UCINET data file not found.
                                                 Please add the '.##d' file in
                                                 the same folder as the header
                                                 file you are trying to
                                                 import. It should also have
                                                 the same name as the header
                                                 file.")
  read_ucinet_header <- function(header_file) {
    UCINET.header <- file(header_file, "rb")
    ignore <- readBin(UCINET.header, what = "int", size = 1)
    headerversion <- paste(
      rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
      rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
      rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
      rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
      rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
      sep = ""
    )
    # Check for correct UCINET version
    if (!(headerversion %in% c("DATE:", "V6404"))) {
      close(UCINET.header)
      snet_abort(paste("Unknown header type; try more recent UCINET file types"))
    }
    # Get ymd and weekday of the UCINET file
    year <- 2000 + readBin(UCINET.header, what = "int", size = 2)
    month <- c(
      "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug",
      "Sep", "Oct", "Nov", "Dec"
    )[readBin(UCINET.header, what = "int", size = 2)]
    day <- readBin(UCINET.header, what = "int", size = 2)
    dow <- c(
      "Monday", "Tuesday", "Wednesday", "Thursday", "Friday",
      "Saturday", "Sunday"
    )[readBin(UCINET.header, what = "int", size = 2)]
    labtype <- readBin(UCINET.header, what = "int", size = 2)
    infile.dt <- c(
      "nodt", "bytedt", "booleandt", "shortintdt", "worddt",
      "smallintdt", "longintdt", "singledt", "realdt", "doubledt",
      "compdt", "extendeddt", "labeldt", "setdt", "stringdt", "pointerdt",
      "chardt", "integerdt", "nodelistdt", "sparsedt", "int64dt"
    )[
      readBin(UCINET.header, what = "int", size = 1)
    ]
    # Get the dimensions of the matrix
    ndim <- readBin(UCINET.header, what = "int", size = 2)
    if (headerversion == "V6404") {
      fct <- 2
    } else {
      fct <- 1
    }
    dims <- c(
      readBin(UCINET.header, what = "int", size = 2 * fct),
      readBin(UCINET.header, what = "int", size = 2 * fct)
    )
    if (ndim == 3) {
      dims[3] <- readBin(UCINET.header, what = "int", size = 2 * fct)
    }
    # Check if user tries to import multiple networks at once.
    # This check fails if it is a time series or multilevel network.
    if (!(ndim == 2 | ndim == 3 & dims[3] == 1)) {
      close(UCINET.header)
      snet_abort(paste("UCINET file with", dims[3], "levels; please convert separately"))
    }
    # Extract the title of the UCINET network
    t.length <- readBin(UCINET.header, what = "int", size = 1)
    if (t.length > 0) {
      titl <- vapply(seq_len(t.length), function(i) {
        rawToChar(readBin(UCINET.header, what = "raw", size = 1))
      }, FUN.VALUE = character(1))
      titl <- paste(titl, collapse = "")
    } else {
      titl <- ""
    }
    haslab <- c(
      readBin(UCINET.header, what = "logical", size = 1),
      readBin(UCINET.header, what = "logical", size = 1)
    )
    if (ndim == 3) {
      haslab[3] <- readBin(UCINET.header, what = "logical", size = 1)
    }
    dim.labels <- list()
    for (arr.dim in seq_along(dims)) {
      if (haslab[arr.dim]) {
        dim.labels[[arr.dim]] <- rep(NA, dims[arr.dim])
        for (i in seq_len(dims[arr.dim])) {
          lab <- ""
          lablen <- readBin(UCINET.header, what = "int", size = 2)
          for (let in seq_len(lablen)) {
            lab <- paste(lab,
                         rawToChar(readBin(UCINET.header, what = "raw", size = 1)),
                         sep = ""
            )
          }
          dim.labels[[arr.dim]][i] <- lab
        }
      }
    }
    # Close file connection
    close(UCINET.header)
    if (ndim == 3 & dims[3] == 1) {
      titl <- dim.labels[[3]][1]
      # warning(paste('UCINET file with one level; level name "',
      # 	titl,'" treated as network name',sep=''))
      ndim <- 2
      dims <- dims[1:2]
      haslab <- haslab[1:2]
      dim.labels <- dim.labels[1:2]
    }
    list(
      headerversion = headerversion,
      date = paste(dow, paste(day, month, year, sep = "-")),
      labtype = labtype,
      infile.dt = infile.dt,
      ndim = ndim,
      dims = dims,
      titl = titl,
      haslab = haslab,
      dim.labels = dim.labels
    )
  }
  # Start of main function code:
  header <- read_ucinet_header(file)
  file <- sub(".##h", "", file)
  # Read in the actual data file ".##d"
  UCINET.data <- file(paste(file, ".##d", sep = ""), "rb")
  thedata <- vector()
  for (i in 1:(header$dims[1] * header$dims[2])) {
    thedata[i] <- readBin(UCINET.data,
                          what = "numeric",
                          size = 4,
                          endian = "little"
    )
  }
  close(UCINET.data)
  # Build the adjacency matrix
  mat <- matrix(thedata,
                nrow = header$dims[2],
                ncol = header$dims[1],
                dimnames = header$dim.labels[c(2, 1)],
                byrow = TRUE
  )
  # The title of the header names the network.
  out <- as_stocnet(mat)
  if (nzchar(header$titl)) out$info$name <- header$titl
  out
}

#' @rdname make_read 
#' @importFrom dplyr bind_rows coalesce filter mutate select everything
#' @export
read_dynetml <- function(file = file.choose()) {
  if(missing(file)) cli::cli_alert_success("Executing: read_dynetml('{file}')")
  if(!grepl("\\.xml$", file, ignore.case = TRUE)) file <- paste0(file, ".xml")
  snet_requires("xml2")
  name <- type <- nodeset <- target <- value <- NULL
  xmlfile <- xml2::read_xml(file)
  xmllist <- xml2::as_list(xmlfile)
  # Getting nodeset
  # to deal with legacy constructions:
  if("MetaMatrix" %in% names(xmllist$DynamicNetwork))
    nodesets <- xmllist$DynamicNetwork$MetaMatrix$nodes else
      nodesets <- xmllist$DynamicNetwork$MetaNetwork$nodes
  nodesets <- dplyr::coalesce(unlist(lapply(nodesets, 
                                            function(x) ifelse(is.null(attr(x, "id")),
                                                               NA_character_, attr(x, "id")))),
                              unlist(lapply(nodesets, 
                                            function(x) ifelse(is.null(attr(x, "type")),
                                                               NA_character_, attr(x, "type")))))
  # to deal with legacy constructions:
  if("MetaMatrix" %in% names(xmllist$DynamicNetwork)){
    nodesets <- unname(rep(nodesets, vapply(xmllist$DynamicNetwork$MetaMatrix$nodes,
                                            function(x) length(x), numeric(1))))
  } else
    nodesets <- unname(rep(nodesets, vapply(xmllist$DynamicNetwork$MetaNetwork$nodes,
                                            function(x) length(x), numeric(1)))) 
  # Getting nodes
  nodes <- xml2::as_list(xml2::xml_find_all(xmlfile, ".//node"))
  nodes <- dplyr::bind_rows(lapply(nodes, function(x){
    values <- sapply(x$properties, function(y) attr(y, "value"))
    attrs <- sapply(x$properties, function(y) attr(y, "name"))
    names(values) <- attrs
    c(name = attr(x, "id"), values)
  }))
  # Add nodeset information if necessary
  if(length(unique(nodesets))==2)
    nodes <- nodes |> dplyr::mutate(type = nodesets == unique(nodesets)[2]) |> 
    dplyr::select(name, type, dplyr::everything()) else if (length(unique(nodesets))>2)
      nodes <- nodes |> dplyr::mutate(nodeset = nodesets) |> 
    dplyr::select(name, nodeset, dplyr::everything())
  
  # Getting edges
  edgelist <- xml2::xml_attrs(xml2::xml_find_all(xmlfile, ".//edge"))
  # to deal with legacy constructions:
  if(length(edgelist)==0) edgelist <- xml2::xml_attrs(xml2::xml_find_all(xmlfile, ".//link"))
  edgelist <- as.data.frame(t(sapply(edgelist, function(x) x, simplify = TRUE)))
  edgelist$type <- NULL
  edgelist$value <- as.numeric(edgelist$value)
  edgelist <- dplyr::filter(edgelist, source %in% nodes$name & target %in% nodes$name)
  edgelist <- dplyr::filter(edgelist, value != 0)
  out <- as_tidygraph(list(nodes = nodes, ties = edgelist))
  net_el <- xml2::xml_find_first(xmlfile, ".//network")
  if(!is.na(xml2::xml_attr(net_el, "isDirected")) &&
     tolower(xml2::xml_attr(net_el, "isDirected")) %in% c("false","0"))
    out <- to_undirected(out)
  out <- as_stocnet(out)
  # Making the network undirected is part of reading it, not a transformation
  # of the network the file describes.
  out$info$transformations <- NULL
  # The meta-network's id names the network, and its properties hold the
  # rest of the network's information.
  meta <- xml2::xml_find_first(xmlfile, "/DynamicNetwork/MetaNetwork")
  if(!inherits(meta, "xml_missing")) {
    id <- xml2::xml_attr(meta, "id")
    if(!is.na(id) && !id %in% c("network", "")) out$info$name <- id
    for(prop in xml2::xml_find_all(meta, "./properties/property")) {
      key <- xml2::xml_attr(prop, "name")
      if(is.na(key) || key %in% c("name", "directed")) next
      out$info[[key]] <- .dynetml_value(xml2::xml_attr(prop, "value"),
                                        xml2::xml_attr(prop, "type"))
    }
  }
  # An element that does not fit the network as read, such as the names of
  # two modes where the file held one, is dropped.
  .conform_info(out)
}

#' @rdname make_read
#' @param ego Logical, whether to add ego as a node in ego-centric formats
#'   such as Network Canvas, where ego is otherwise only recorded at the level
#'   of the network. By default TRUE.
#'   Where ego is added, ties from ego to each of its alters are also added,
#'   and every tie gains a 'by' column identifying the ego that reported it,
#'   which makes the network an egocentric network (see [is_egocentric()]).
#' @importFrom igraph set_graph_attr
#' @export
read_graphml <- function(file = file.choose(), ego = TRUE) {
  if(missing(file)) snet_success("Executing: read_graphml('{file}')")
  if(!grepl("\\.graphml$", file, ignore.case = TRUE))
    file <- paste0(file, ".graphml")
  snet_requires("xml2")
  xmlfile <- xml2::read_xml(file)
  # Network Canvas is identified by its namespace before it is stripped
  netcanvas <- any(grepl("schema.networkcanvas.com",
                         as.character(xml2::xml_ns(xmlfile)), fixed = TRUE))
  xml2::xml_ns_strip(xmlfile)
  key_map <- .graphml_keys(xmlfile)
  graphs <- xml2::xml_find_all(xmlfile, "/graphml/graph")
  if(length(graphs) == 0) snet_abort("No graphs found in {.file {file}}.")
  parsed <- lapply(graphs, .graphml_parse, key_map = key_map)
  # The builders return an igraph, since they are written against it,
  # and the network is coerced once here, at the boundary of the function.
  if(netcanvas) {
    snet_minor_info("Reading {length(parsed)} Network Canvas session{?s}.")
    out <- as_stocnet(.netcanvas_build(parsed, key_map = key_map, ego = ego))
    # Each ego names alters of its own, which is an egocentric design and not
    # a cognitive social structure, however the reporters are recorded.
    if(ego) out <- mutate_info(out, observation = "egocentric")
    out
  } else as_stocnet(.decode_graph_attrs(.graphml_build(parsed)))
}

# Maps each <key> declaration to its human-readable name, type, scope, and
# default. GraphML requires key ids to be NMTOKENs, so exporters such as
# Network Canvas put variable UUIDs in `id` and the readable name in
# `attr.name`; we always report the latter.
.graphml_keys <- function(xmlfile) {
  keys <- xml2::xml_find_all(xmlfile, "/graphml/key")
  if(length(keys) == 0) return(list())
  ids <- xml2::xml_attr(keys, "id")
  nms <- xml2::xml_attr(keys, "attr.name")
  nms[is.na(nms)] <- ids[is.na(nms)]
  typs <- xml2::xml_attr(keys, "attr.type")
  typs[is.na(typs)] <- "string"
  fors <- xml2::xml_attr(keys, "for")
  fors[is.na(fors)] <- "all"
  defs <- vapply(keys, function(k) {
    d <- xml2::xml_find_first(k, "./default")
    if(inherits(d, "xml_missing")) NA_character_ else xml2::xml_text(d)
  }, character(1))
  out <- lapply(seq_along(ids), function(i)
    list(name = nms[i], type = typs[i], scope = fors[i], default = defs[i]))
  stats::setNames(out, ids)
}

.graphml_cast <- function(x, type) {
  switch(type,
         boolean = ,
         bool = ifelse(is.na(x), NA, tolower(trimws(x)) %in% c("true", "1")),
         int = ,
         integer = ,
         long = suppressWarnings(as.integer(x)),
         float = ,
         double = suppressWarnings(as.numeric(x)),
         as.character(x))
}

# Collects the <data> children of a set of elements into a data frame,
# one column per applicable <key>. Note that keys declared for="all" apply to
# both nodes and ties; igraph's reader discards these entirely.
.graphml_data <- function(els, key_map, scope) {
  if(length(els) == 0 || length(key_map) == 0) return(NULL)
  valid <- names(key_map)[vapply(key_map, function(k)
    k$scope %in% c("all", scope), logical(1))]
  if(length(valid) == 0) return(NULL)
  vals <- lapply(els, function(e) {
    d <- xml2::xml_find_all(e, "./data")
    if(length(d) == 0) return(stats::setNames(character(0), character(0)))
    stats::setNames(xml2::xml_text(d), xml2::xml_attr(d, "key"))
  })
  present <- unique(unlist(lapply(vals, names)))
  defaulted <- valid[vapply(key_map[valid], function(k)
    !is.na(k$default), logical(1))]
  used <- union(intersect(valid, present), defaulted)
  if(length(used) == 0) return(NULL)
  cols <- lapply(used, function(k) {
    raw <- vapply(vals, function(v)
      if(k %in% names(v)) v[[k]] else NA_character_, character(1))
    if(!is.na(key_map[[k]]$default)) raw[is.na(raw)] <- key_map[[k]]$default
    .graphml_cast(raw, key_map[[k]]$type)
  })
  names(cols) <- make.unique(vapply(key_map[used], function(k)
    k$name, character(1)))
  data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}

.graphml_parse <- function(g, key_map) {
  nds <- xml2::xml_find_all(g, "./node")
  eds <- xml2::xml_find_all(g, "./edge")
  list(ids = xml2::xml_attr(nds, "id"),
       nodes = .graphml_data(nds, key_map, "node"),
       ties = .graphml_data(eds, key_map, "edge"),
       from = xml2::xml_attr(eds, "source"),
       to = xml2::xml_attr(eds, "target"),
       info = .graphml_data(list(g), key_map, "graph"),
       meta = xml2::xml_attrs(g),
       directed = !identical(xml2::xml_attr(g, "edgedefault"), "undirected"))
}

# Assembles ordinary (non-Network Canvas) GraphML. Where a file holds several
# graphs, all are retained as components rather than silently dropping all but
# the first, as igraph's reader does.
.graphml_build <- function(parsed) {
  if(length(parsed) > 1) {
    snet_minor_info(paste("Found {length(parsed)} graphs;",
                          "combining them into a single network,",
                          "distinguished by a 'graph' node attribute."))
    for(i in seq_along(parsed)) {
      parsed[[i]]$ids <- paste0(i, ":", parsed[[i]]$ids)
      parsed[[i]]$from <- paste0(i, ":", parsed[[i]]$from)
      parsed[[i]]$to <- paste0(i, ":", parsed[[i]]$to)
      gid <- parsed[[i]]$meta[["id"]] %||% as.character(i)
      parsed[[i]]$nodes <- .bind_col(parsed[[i]]$nodes,
                                     "graph", gid, length(parsed[[i]]$ids))
    }
  }
  ids <- unlist(lapply(parsed, `[[`, "ids"))
  nodes <- dplyr::bind_rows(lapply(parsed, `[[`, "nodes"))
  ties <- dplyr::bind_rows(lapply(parsed, `[[`, "ties"))
  from <- unlist(lapply(parsed, `[[`, "from"))
  to <- unlist(lapply(parsed, `[[`, "to"))
  # Only label the network where the file actually names its nodes;
  # node ids alone are an export artefact, and promoting them to names would
  # spuriously label otherwise unlabelled networks.
  if(is.null(nodes) || ncol(nodes) == 0)
    nodes <- data.frame(row.names = seq_along(ids))
  # Retained for parity with igraph's reader, and so that nodes can be traced
  # back to the file, but only where it says something the names do not.
  # The ids that igraph's writer gives, "n0", "n1", and so on, are positions too.
  if(!"id" %in% names(nodes) && !identical(ids, as.character(seq_along(ids))) &&
     !identical(ids, paste0("n", seq_along(ids) - 1)))
    nodes$id <- ids
  if(any(c("name", "label") %in% names(nodes))) {
    if(!"name" %in% names(nodes)) nodes$name <- nodes$label
    nodes$name <- make.unique(as.character(nodes$name))
    nodes <- nodes[, c("name", setdiff(names(nodes), "name")), drop = FALSE]
    idmap <- stats::setNames(nodes$name, ids)
    el <- data.frame(from = unname(idmap[from]), to = unname(idmap[to]),
                     stringsAsFactors = FALSE)
  } else el <- data.frame(from = match(from, ids), to = match(to, ids))
  if(!is.null(ties) && nrow(ties) == nrow(el))
    el <- cbind(el, ties[, setdiff(names(ties), c("from", "to")), drop = FALSE])
  # Constructed undirected directly rather than via to_undirected(), which
  # collapses ties using igraph's default edge.attr.comb and so would discard
  # every tie attribute read above.
  out <- .graphml_graph(nodes, el,
                        any(vapply(parsed, `[[`, logical(1), "directed")))
  info <- parsed[[1]]$info
  if(!is.null(info)) for(nm in names(info))
    out <- igraph::set_graph_attr(out, nm, info[[1, nm]])
  out
}

#' @importFrom tidygraph tbl_graph
.graphml_graph <- function(nodes, ties, directed) {
  tidygraph::tbl_graph(nodes = nodes, edges = ties, directed = directed)
}

.bind_col <- function(df, name, value, n) {
  if(is.null(df)) df <- data.frame(row.names = seq_len(n))
  df[[name]] <- value
  df
}

.rename_col <- function(df, from, to) {
  if(!is.null(df) && from %in% names(df)) names(df)[names(df) == from] <- to
  df
}

# Network Canvas ####

# Network Canvas exports one <graph> per interview session, holding that
# session's alters and the ties between them. Ego is recorded not as a node but
# as <data> on the graph itself, and ego-alter ties are left implicit.
# Since every tie in a session was reported by that session's ego, the sessions
# can be combined into one network in which the reporter of each tie is
# recorded in a 'by' column, i.e. an egocentric network.
.netcanvas_build <- function(parsed, key_map, ego = TRUE) {
  sessions <- lapply(seq_along(parsed), function(i)
    .netcanvas_session(parsed[[i]], i, ego))
  nodes <- dplyr::bind_rows(lapply(sessions, `[[`, "nodes"))
  ties <- dplyr::bind_rows(lapply(sessions, `[[`, "ties"))
  # Node ids are only unique within a session, and alters in different sessions
  # are different people even where they share a name, so names are
  # disambiguated before ties are resolved against them.
  nodes$name <- make.unique(as.character(nodes$name))
  ties$from <- nodes$name[match(ties$from, nodes$.key)]
  ties$to <- nodes$name[match(ties$to, nodes$.key)]
  if(ego) {
    ties$by <- match(ties$by, nodes$.key)
    ties <- ties[, c("from", "to", "by",
                     setdiff(names(ties), c("from", "to", "by"))),
                 drop = FALSE]
  }
  nodes$.key <- NULL
  if(!ego) nodes$ego <- NULL
  nodes <- .netcanvas_categories(nodes, key_map)
  nodes <- .netcanvas_layout(nodes)
  nodes <- nodes[, c("name", setdiff(names(nodes), "name")), drop = FALSE]
  out <- .graphml_graph(nodes, ties,
                        any(vapply(parsed, `[[`, logical(1), "directed")))
  if(length(parsed) == 1) {
    meta <- parsed[[1]]$meta
    out <- add_info(out, method = "interview", boundary = "ego",
                    source = "empirical",
                    name = meta[["protocolName"]] %||% NULL)
  }
  out
}

.netcanvas_session <- function(p, i, ego) {
  n <- length(p$ids)
  nodes <- p$nodes
  if(is.null(nodes)) nodes <- data.frame(row.names = seq_len(n))
  nodes$name <- if("name" %in% names(nodes)) as.character(nodes$name) else
    if("label" %in% names(nodes)) as.character(nodes$label) else p$ids
  nodes$label <- NULL
  # Node and tie types are declared for="all" in Network Canvas exports, which
  # is precisely what igraph's reader discards.
  nodes <- .rename_col(nodes, "networkCanvasType", "nodeset")
  nodes <- .rename_col(nodes, "networkCanvasUUID", "uuid")
  nodes$.key <- paste0(i, ":", p$ids)
  nodes$ego <- FALSE
  el <- data.frame(from = paste0(i, ":", p$from), to = paste0(i, ":", p$to),
                   stringsAsFactors = FALSE)
  if(!is.null(p$ties)) {
    p$ties <- .rename_col(p$ties, "networkCanvasType", "type")
    p$ties <- .rename_col(p$ties, "networkCanvasUUID", "uuid")
    el <- cbind(el, p$ties[, setdiff(names(p$ties), c("from", "to")),
                           drop = FALSE])
  }
  if(ego) {
    egokey <- paste0(i, ":ego")
    egorow <- p$info
    if(is.null(egorow)) egorow <- data.frame(row.names = 1L)
    egorow <- .rename_col(egorow, "networkCanvasUUID", "uuid")
    egorow$name <- as.character(egorow$ego_name %||%
                                  p$meta[["caseId"]] %||% paste0("ego", i))
    egorow$ego_name <- NULL
    egorow$.key <- egokey
    egorow$ego <- TRUE
    egorow$nodeset <- "ego"
    nodes <- dplyr::bind_rows(nodes, egorow)
    egoties <- data.frame(from = egokey, to = paste0(i, ":", p$ids),
                          stringsAsFactors = FALSE)
    # Distinguished as their own layer, since eliciting an alter is not the
    # same relation as any of the tie types collected between alters.
    if("type" %in% names(el)) egoties$type <- "ego"
    el <- dplyr::bind_rows(el, egoties)
    el$by <- egokey
  }
  # Session metadata is carried on the nodes so that it survives combination
  # with the other sessions.
  meta <- p$meta[setdiff(names(p$meta), c("edgedefault", "id"))]
  for(nm in names(meta)) nodes[[nm]] <- unname(meta[[nm]])
  list(nodes = nodes, ties = el)
}

# Network Canvas expands every categorical variable into one boolean key per
# option, since its categoricals are natively multi-select. The option groups
# are recovered exactly from the <key> declarations -- ids are
# '<variable uuid>_<hash of option>' while names are '<variable>_<option>' --
# rather than guessed from patterns in the column names. Groups are collapsed to
# a factor only where no case selected more than one option; genuinely
# multi-select variables are left as they are rather than dropped.
.netcanvas_categories <- function(nodes, key_map) {
  ids <- names(key_map)
  cand <- ids[vapply(key_map, function(k)
    identical(k$type, "boolean"), logical(1)) & grepl("_", ids)]
  if(length(cand) < 2) return(nodes)
  groups <- split(cand, sub("_[^_]+$", "", cand))
  groups <- groups[lengths(groups) > 1]
  wide <- character(0)
  for(grp in groups) {
    nms <- vapply(key_map[grp], function(k) k$name, character(1))
    stem <- sub("_+$", "", .common_prefix(nms))
    if(stem == "" || !all(nms %in% names(nodes))) next
    opts <- substring(nms, nchar(stem) + 2L)
    if(any(opts == "")) next
    mat <- as.matrix(nodes[, nms, drop = FALSE]) == TRUE
    mat[is.na(mat)] <- FALSE
    if(any(rowSums(mat) > 1)) {
      wide <- c(wide, stem)
      next
    }
    picked <- apply(mat, 1, function(r)
      if(any(r)) opts[which(r)[1]] else NA_character_)
    nodes[nms] <- NULL
    nodes[[stem]] <- factor(picked, levels = opts)
  }
  if(length(wide) > 0)
    snet_minor_info(paste("Multiple selections found for {.var {wide}};",
                          "left as indicator columns."))
  nodes
}

.common_prefix <- function(x) {
  if(length(x) == 1) return(x)
  chars <- strsplit(x, "", fixed = TRUE)
  k <- 0L
  for(j in seq_len(min(lengths(chars)))) {
    if(length(unique(vapply(chars, `[`, character(1), j))) == 1L) k <- j else break
  }
  substr(x[1], 1L, k)
}

# Network Canvas splits layout variables into '<name>_X' and '<name>_Y' keys.
# These are lowercased to match its CSV export, and a lone layout is exposed as
# plain 'x' and 'y' so that it can be used directly when plotting.
.netcanvas_layout <- function(nodes) {
  xs <- grep("_X$", names(nodes), value = TRUE)
  ys <- grep("_Y$", names(nodes), value = TRUE)
  stems <- intersect(sub("_X$", "", xs), sub("_Y$", "", ys))
  if(length(stems) == 0) return(nodes)
  if(length(stems) == 1 && !any(c("x", "y") %in% names(nodes))) {
    nodes <- .rename_col(nodes, paste0(stems, "_X"), "x")
    nodes <- .rename_col(nodes, paste0(stems, "_Y"), "y")
  } else for(s in stems) {
    nodes <- .rename_col(nodes, paste0(s, "_X"), paste0(s, "_x"))
    nodes <- .rename_col(nodes, paste0(s, "_Y"), paste0(s, "_y"))
  }
  nodes
}

#' @rdname make_read
#' @export
read_gml <- function(file = file.choose()) {
  if(missing(file)) cli::cli_alert_success("Executing: read_gml('{file}')")
  if(!grepl("\\.gml$", file, ignore.case = TRUE)) file <- paste0(file, ".gml")
  g <- .decode_graph_attrs(igraph::read_graph(file, format = "gml"))
  # GML requires an id for every node, which `write_gml()` and most other
  # writers number from 0, so an id that only counts the nodes is dropped.
  if("id" %in% igraph::vertex_attr_names(g) &&
     isTRUE(all(igraph::V(g)$id == seq_len(igraph::vcount(g)) - 1)))
    g <- igraph::delete_vertex_attr(g, "id")
  # GML has no logical type, so `write_gml()` records which were logical.
  for (what in c("graph", "nodes", "ties")) {
    marker <- paste0("snetlogical", what)
    if (!marker %in% igraph::graph_attr_names(g)) next
    for (a in igraph::graph_attr(g, marker)) {
      if (what == "graph" && a %in% igraph::graph_attr_names(g))
        igraph::graph_attr(g, a) <- as.logical(igraph::graph_attr(g, a))
      if (what == "nodes" && a %in% igraph::vertex_attr_names(g))
        igraph::vertex_attr(g, a) <- as.logical(igraph::vertex_attr(g, a))
      if (what == "ties" && a %in% igraph::edge_attr_names(g))
        igraph::edge_attr(g, a) <- as.logical(igraph::edge_attr(g, a))
    }
    g <- igraph::delete_graph_attr(g, marker)
  }
  as_stocnet(g)
}

#' @rdname make_read
#' @export
read_gdf <- function(file = file.choose()) {
  if(missing(file)) cli::cli_alert_success("Executing: read_gdf('{file}')")
  if(!grepl("\\.gdf$", file, ignore.case = TRUE)) file <- paste0(file, ".gdf")
  gdf <- readLines(file)
  
  edge_place <- grep("edgedef>", gdf)
  if (length(edge_place) > 0) {
    has_edge_data <- length(length(edge_place):length(gdf)) > 1
    node_data <- gdf[1:(edge_place - 1)]
  } else {
    has_edge_data <- FALSE
    node_data <- gdf
  }
  
  if (has_edge_data) {
    snet_minor_info("Extracting tie data.")
    edge_data <- gdf[edge_place:length(gdf)]
    edge_data[1] <- sub("edgedef>node", "node", edge_data[1])
    edge_data <- read.table(text = edge_data, sep = ",", 
                            header = TRUE, stringsAsFactors = FALSE)
    if(is.numeric(edge_data[,1])) edge_data[,1] <- as.character(edge_data[,1])
    if(is.numeric(edge_data[,2])) edge_data[,2] <- as.character(edge_data[,2])
    names(edge_data) <- c("from","to")
  } else {
    snet_minor_info("No tie data found.")
    edge_data <- data.frame()
  }
  
  snet_minor_info("Extracting node data")
  node_data[1] <- gsub("nodedef>name", "name", node_data[1])
  node_data[1] <- paste0(
    sapply(strsplit(node_data[1], ","),
           function(x) gsub("^(.*) [A-Z]+$", "\\1", x)),
    collapse = ","
  )
  
  ## Some links have commas in them without quotation marks, thus messing
  ## up the fread. We just remove troubled rows, and check n commas in
  ## the header row
  n_sep <- lengths(regmatches(node_data, gregexpr(",", node_data)))
  bad_apples <- which(n_sep != stats::median(n_sep[2:length(n_sep)]))
  bad_apples <- bad_apples[bad_apples != 1]
  if (length(bad_apples) > 0) {
    node_data <- node_data[-bad_apples]
    snet_minor_info("Removed {length(bad_apples)} row{?s} due to comma errors.")
  }
  if (n_sep[1] < stats::median(n_sep)) {
    node_data[1] <- paste0(
      node_data[1],
      paste0(rep(",", (stats::median(n_sep[2:length(n_sep)]) - n_sep[1])),
             collapse = "")
    )
  }
  
  ## The combine and fread, if there is any node data.
  if (length(node_data) > 1) {
    node_data <- data.frame(do.call(rbind, strsplit(node_data, ",")))
    names(node_data) <- node_data[1,]
    node_data <- node_data[-1, , drop = FALSE]
  } else {
    snet_minor_info("No node data found.")
    node_data <- data.frame()
    has_node_data <- FALSE
  }
  
  as_stocnet(as_tidygraph(list(nodes = node_data, ties = edge_data)))
}

# GEXF ####

#' @rdname make_read
#' @importFrom igraph set_graph_attr
#' @export
read_gexf <- function(file = file.choose()) {
  if(missing(file)) snet_success("Executing: read_gexf('{file}')")
  if(!grepl("\\.gexf$", file, ignore.case = TRUE)) file <- paste0(file, ".gexf")
  snet_requires("xml2")
  xmlfile <- xml2::read_xml(file)
  xml2::xml_ns_strip(xmlfile)
  graph <- xml2::xml_find_first(xmlfile, "/gexf/graph")
  if(inherits(graph, "xml_missing"))
    snet_abort("No graph found in {.file {file}}.")
  decl <- .gexf_declarations(graph)
  nds <- xml2::xml_find_all(graph, "./nodes//node")
  eds <- xml2::xml_find_all(graph, "./edges//edge")
  if(length(nds) == 0) snet_abort("No nodes found in {.file {file}}.")
  ids <- xml2::xml_attr(nds, "id")
  nodes <- .gexf_values(nds, decl$node)
  nodes <- .gexf_when(nds, nodes)
  nodes <- .gexf_viz(nds, nodes)
  nodes <- .gexf_parents(nds, nodes)
  nodes <- .gexf_label(nds, nodes, ids)
  # An isolate appears in no tie, so a network whose nodes say nothing else
  # still needs a row for each of them to keep its size.
  if(is.null(nodes) || ncol(nodes) == 0)
    nodes <- data.frame(row.names = seq_along(ids))
  ties <- .gexf_ties(eds, decl$edge, ids, graph)
  out <- .graphml_graph(nodes, ties$el, ties$directed)
  meta <- xml2::xml_find_first(xmlfile, "/gexf/meta")
  if(!inherits(meta, "xml_missing"))
    for(ch in xml2::xml_children(meta)) {
      key <- xml2::xml_name(ch)
      value <- xml2::xml_text(ch)
      # The description is the one place GEXF has for a network's name,
      # and `write_gexf()` writes the name there.
      if(key == "description") key <- "name"
      # That manynet wrote the file says nothing about the network.
      if(key == "creator" && value == "manynet") next
      out <- igraph::set_graph_attr(out, key, value)
    }
  as_stocnet(out)
}

# Maps each <attribute> declaration to its title, type, and default.
# GEXF keys attvalues by the declaration's id, and holds the readable name in
# `title`; we always report the latter. Where the class is not declared,
# the specification takes the declarations to be for nodes.
.gexf_declarations <- function(graph) {
  out <- lapply(c(node = "node", edge = "edge"), function(cls) {
    path <- paste0("./attributes[@class='", cls, "']/attribute")
    if(cls == "node")
      path <- paste0(path, " | ./attributes[not(@class)]/attribute")
    at <- xml2::xml_find_all(graph, path)
    if(length(at) == 0) return(list())
    ids <- xml2::xml_attr(at, "id")
    ttl <- xml2::xml_attr(at, "title")
    ttl[is.na(ttl)] <- ids[is.na(ttl)]
    typ <- xml2::xml_attr(at, "type")
    typ[is.na(typ)] <- "string"
    def <- vapply(at, function(a) {
      d <- xml2::xml_find_first(a, "./default")
      if(inherits(d, "xml_missing")) NA_character_ else xml2::xml_text(d)
    }, character(1))
    stats::setNames(lapply(seq_along(ids), function(i)
      list(name = ttl[i], type = typ[i], default = def[i])), ids)
  })
  out
}

# Collects the <attvalue> children of a set of elements into a data frame,
# one column per declared attribute. A dynamic file records one attvalue per
# spell, so only the first value of each attribute is taken.
.gexf_values <- function(els, decl) {
  if(length(els) == 0 || length(decl) == 0) return(NULL)
  titles <- vapply(decl, function(d) d$name, character(1))
  vals <- lapply(els, function(e) {
    a <- xml2::xml_find_all(e, "./attvalues/attvalue")
    if(length(a) == 0) return(stats::setNames(character(0), character(0)))
    k <- xml2::xml_attr(a, "for")
    # some exporters key each attvalue by title rather than by id
    k[is.na(k)] <- names(decl)[match(xml2::xml_attr(a, "title")[is.na(k)],
                                     titles)]
    v <- xml2::xml_attr(a, "value")
    ok <- !is.na(k) & !duplicated(k)
    stats::setNames(v[ok], k[ok])
  })
  present <- unique(unlist(lapply(vals, names)))
  defaulted <- names(decl)[vapply(decl, function(d)
    !is.na(d$default), logical(1))]
  used <- union(intersect(names(decl), present), defaulted)
  if(length(used) == 0) return(NULL)
  cols <- lapply(used, function(k) {
    raw <- vapply(vals, function(v)
      if(k %in% names(v)) v[[k]] else NA_character_, character(1))
    if(!is.na(decl[[k]]$default)) raw[is.na(raw)] <- decl[[k]]$default
    .graphml_cast(raw, decl[[k]]$type)
  })
  names(cols) <- make.unique(unname(titles[used]))
  data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}

# Dynamic files time-stamp nodes and ties either on the element itself or in
# one or more <spell> children; the first spell is taken where both are given.
.gexf_when <- function(els, df) {
  n <- length(els)
  if(n == 0) return(df)
  for(w in c("start", "end")) {
    v <- vapply(els, function(e) {
      x <- xml2::xml_attr(e, w)
      if(is.na(x)) {
        s <- xml2::xml_find_first(e, "./spells/spell")
        if(!inherits(s, "xml_missing")) x <- xml2::xml_attr(s, w)
      }
      x
    }, character(1))
    if(all(is.na(v))) next
    num <- suppressWarnings(as.numeric(v))
    df <- .bind_col(df, w, if(identical(is.na(num), is.na(v))) num else v, n)
  }
  df
}

# Gephi records layout, size, and colour in the viz namespace rather than as
# declared attributes. Positions are exposed as 'x' and 'y' so that they can be
# used directly when plotting.
.gexf_viz <- function(els, df) {
  n <- length(els)
  if(n == 0) return(df)
  # Matched by local name, since the viz namespace survives xml_ns_strip(),
  # which strips only the default namespace.
  vizattr <- function(el, val) vapply(els, function(e) {
    p <- xml2::xml_find_first(e, paste0("./*[local-name()='", el, "']"))
    if(inherits(p, "xml_missing")) NA_character_ else xml2::xml_attr(p, val)
  }, character(1))
  for(w in c("x", "y", "z")) {
    v <- suppressWarnings(as.numeric(vizattr("position", w)))
    if(!all(is.na(v))) df <- .bind_col(df, w, v, n)
  }
  size <- suppressWarnings(as.numeric(vizattr("size", "value")))
  if(!all(is.na(size))) df <- .bind_col(df, "size", size, n)
  rgb <- lapply(c("r", "g", "b"), function(w)
    suppressWarnings(as.integer(vizattr("color", w))))
  if(!all(is.na(rgb[[1]]))) {
    col <- sprintf("#%02X%02X%02X", rgb[[1]], rgb[[2]], rgb[[3]])
    col[is.na(rgb[[1]]) | is.na(rgb[[2]]) | is.na(rgb[[3]])] <- NA_character_
    df <- .bind_col(df, "color", col, n)
  }
  df
}

# GEXF nests nodes to record a hierarchy, and also allows a node to point at
# its parent with a 'pid'. Either way the parent is retained as an attribute.
.gexf_parents <- function(els, df) {
  n <- length(els)
  if(n == 0) return(df)
  pid <- xml2::xml_attr(els, "pid")
  nested <- vapply(els, function(e) {
    p <- xml2::xml_parent(xml2::xml_parent(e))
    if(identical(xml2::xml_name(p), "node")) xml2::xml_attr(p, "id") else
      NA_character_
  }, character(1))
  pid[is.na(pid)] <- nested[is.na(pid)]
  if(all(is.na(pid))) return(df)
  .bind_col(df, "parent", pid, n)
}

# Node ids are required by the format, so they are an export artefact rather
# than names; only labels name the nodes, as in read_graphml().
.gexf_label <- function(els, df, ids) {
  labs <- xml2::xml_attr(els, "label")
  if(all(is.na(labs))) return(df)
  labs[is.na(labs)] <- ids[is.na(labs)]
  df <- .bind_col(df, "name", make.unique(labs), length(ids))
  df[, c("name", setdiff(names(df), "name")), drop = FALSE]
}

.gexf_ties <- function(els, decl, ids, graph) {
  n <- length(els)
  defdir <- xml2::xml_attr(graph, "defaultedgetype")
  if(is.na(defdir)) defdir <- "undirected"
  if(n == 0) return(list(el = data.frame(from = integer(0), to = integer(0)),
                         directed = defdir %in% c("directed", "mutual")))
  el <- data.frame(from = match(xml2::xml_attr(els, "source"), ids),
                   to = match(xml2::xml_attr(els, "target"), ids))
  weight <- suppressWarnings(as.numeric(xml2::xml_attr(els, "weight")))
  if(!all(is.na(weight))) {
    weight[is.na(weight)] <- 1
    el$weight <- weight
  }
  vals <- .gexf_values(els, decl)
  if(!is.null(vals))
    el <- cbind(el, vals[, setdiff(names(vals), names(el)), drop = FALSE])
  el <- .gexf_when(els, el)
  types <- xml2::xml_attr(els, "type")
  types[is.na(types)] <- defdir
  keep <- !is.na(el$from) & !is.na(el$to)
  if(any(!keep)) {
    snet_minor_info("Dropped {sum(!keep)} tie{?s} with unmatched endpoints.")
    el <- el[keep, , drop = FALSE]
    types <- types[keep]
  }
  directed <- any(types %in% c("directed", "mutual"))
  # A network is directed or not as a whole, so ties the file declares
  # undirected or mutual are reciprocated where the rest are directed.
  if(directed) {
    both <- types != "directed" & el$from != el$to
    if(any(both)) {
      snet_minor_info(paste("Reciprocating {sum(both)} tie{?s}",
                            "declared undirected or mutual."))
      rec <- el[both, , drop = FALSE]
      rec[c("from", "to")] <- rec[c("to", "from")]
      el <- rbind(el, rec)
    }
  }
  list(el = el, directed = directed)
}

# Write ####

#' Making networks to external files
#'
#' @description 
#'   Researchers may want to save or work with networks outside R.
#'   The following functions offer ways to export to some common external
#'   file formats:
#' 
#'   - `write_matrix()` exports an adjacency matrix to a .csv file.
#'   - `write_edgelist()` exports an edgelist to a .csv file.
#'   - `write_nodelist()` exports a nodelist to a .csv file.
#'   - `write_pajek()` exports Pajek .net files.
#'   - `write_ucinet()` exports a pair of UCINET files in V6404 file format (.##h, .##d).
#'   - `write_dynetml()` exports DyNetML interchange format files.
#'   - `write_graphml()` exports GraphML files.
#'   - `write_gml()` exports GML files.
#'   - `write_gdf()` exports GDF files.
#'   - `write_gexf()` exports GEXF files, for example for use in Gephi.
#'   - `write_hif()` exports a hypergraph as a Hypergraph Interchange Format
#'   (HIF) file, which the main hypergraph libraries read.
#'   - `write_geojson()` exports a spatial network as a GeoJSON file,
#'   for example for use in a geographic information system.
#' @details
#'   Note that these functions are not as actively maintained as others
#'   in the package, so please let us know if any are not currently working
#'   for you or if there are missing import routines
#'   by [raising an issue on Github](https://github.com/stocnet/manynet/issues).
#'
#'   `write_gexf()` writes the node and tie attributes as declared attributes,
#'   except that 'x', 'y', 'z', 'size', and 'color' are written as the
#'   visualisation elements Gephi reads,
#'   and 'start' and 'end' are written as times, which makes the file dynamic.
#'   Only a hexadecimal colour is written as a visualisation element.
#'   A colour named some other way, such as "red",
#'   is written as an ordinary attribute, which reads back unchanged.
#'   Node names are written as labels, since node ids are required by the format
#'   and so are written as positions in the network.
#'
#'   `write_hif()` writes a hypergraph in the Hypergraph Interchange Format.
#'   A network that is not a hypergraph is written as one,
#'   as [to_hypergraph()] reformats it.
#'   Nodes and hyperedges are identified by their labels where they have them,
#'   and otherwise by their positions.
#'
#'   `write_geojson()` writes a spatial network (see [is_spatial()]),
#'   with each node as a point and each tie as a line between two nodes,
#'   and with their attributes as the properties of those features.
#'   Since a network does not hold the shape of a tie, each line is straight.
#'   A height the nodes have, as 'z', 'elevation', 'altitude', or 'alt',
#'   is written as the third coordinate of their positions,
#'   and so is read back as 'z'.
#'   The direction of a tie is not written.
#' @inheritParams mark_is
#' @param filename Character string filename.
#'   If missing, the files will have the same name as the object
#'   and be saved to the working directory.
#'   An appropriate extension will be added if not included.
#' @param name Character string to name the network internally, e.g. in UCINET.
#'   By default the name will be the same as the object.
#' @param ... Additional parameters passed to the write function.
#' @return The `write_`functions export to different file formats,
#'   depending on the function.
#' @family makes
#' @source 
#' `write_ucinet()` kindly supplied by Christian Steglich, 
#' constructed on 18 June 2015.
#' @importFrom utils write.csv write.csv2
#' @name make_write
#' @seealso [as]
NULL

#' @rdname make_write 
#' @export
write_matrix <- function(.data,
                         filename,
                         ...) {
  if (missing(.data)) {
    Abruzzo <- Campania <- Calabria <- Puglia <- NULL
    Abruzzo <- c(1, 0.76, 0.8, 0.90)
    Campania <- c(0.76, 1, 0.62, 0.69)
    Calabria <- c(0.80, 0.62, 1, 0.85)
    Puglia <- c(0.90, 0.69, 0.85, 1)
    out <- data.frame(Abruzzo, Campania, Calabria, Puglia)
    row.names(out)<- c('Abruzzo','Campania', 'Calabria', 'Puglia')
    out <- as_matrix(out)
    object_name <- "test"
  } else {
    object_name <- deparse(substitute(.data))
    out <- as_matrix(.data)
  }
  if (missing(filename)){
    filename <- paste0(getwd(), "/", object_name, ".csv")
    snet_success("Writing to {.file {filename}}")
  } 
  if(!grepl("\\.csv$", filename)) filename <- paste0(filename, ".csv")
  write.csv(out, file = filename, row.names = FALSE)
}

#' @rdname make_write 
#' @export
write_edgelist <- function(.data,
                           filename,
                           ...) {
  if (missing(.data)) {
    out <- data.frame(
      from = c("A", "B", "C"),
      to = c("B", "C", "A"),
      weight = c(1.1, 11, 110)
    )
    object_name <- "test"
  } else {
    object_name <- deparse(substitute(.data))
    out <- as.data.frame(as_edgelist(.data))
  }
  if (missing(filename)){
    filename <- paste0(getwd(), "/", object_name, "-edges.csv")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.csv$", filename)) filename <- paste0(filename, ".csv")
  write.csv(out, file = filename, row.names = FALSE, ...)
}

#' @rdname make_write
#' @export
write_nodelist <- function(.data,
                           filename,
                           # name,
                           ...) {
  if (missing(.data)) {
    out <- data.frame(
      type = c(FALSE, FALSE, TRUE),
      name = c("A", "B", "C")
    )
    object_name <- "test"
  } else {
    object_name <- deparse(substitute(.data))
    out <- as.data.frame(as_tidygraph(.data))
  }
  if (missing(filename)){
    filename <- paste0(getwd(), "/", object_name, "-nodes.csv")
    snet_success("Writing to {.file {filename}}")
  } 
  if(!grepl("\\.csv$", filename)) filename <- paste0(filename, ".csv")
  write.csv(out, file = filename, row.names = FALSE, ...)
}

#' @rdname make_write 
#' @importFrom igraph write_graph
#' @export
write_pajek <- function(.data,
                        filename,
                        ...) {
  if (missing(filename)) {
    object_name <- deparse(substitute(.data))
    filename <- paste0(getwd(), "/", object_name, ".net")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.(net|paj)$", filename, ignore.case = TRUE))
    filename <- paste0(filename, ".net")
  # igraph's writer puts every tie in one section, so a network of several
  # layers is written here, with a section of its own for each layer.
  if(is_multiplex(.data)) {
    .pajek_write_layers(.data, filename)
  } else {
    g <- as_igraph(.data)
    # igraph's Pajek writer labels the vertices from an 'id' attribute.
    if(is_labelled(g)) igraph::V(g)$id <- igraph::V(g)$name
    igraph::write_graph(g,
                        file = filename,
                        format = "pajek",
                        ...
    )
  }
  # Pajek names a network on its '*Network' line, and ignores a line that
  # starts with '%', so the rest of the network's information is written as
  # such comments, which `read_pajek()` reads back.
  writeLines(c(.pajek_info_lines(.info_of(.data)), readLines(filename)), filename)
  invisible(filename)
}

#' @rdname make_write
#' @importFrom utils askYesNo
#' @return A pair of UCINET files in V6404 file format (.##h, .##d)
#' @export
write_ucinet <- function(.data,
                         filename,
                         name) {
  object_name <- deparse(substitute(.data))
  if (missing(filename)) filename <- paste0(getwd(), "/", object_name)
  # The header holds a title of up to 255 characters, which is the network's
  # name where it has one, and otherwise the name of the object.
  if (missing(name)) name <- .info_of(.data)$name %||% object_name
  name <- substr(as.character(name)[1], 1, 255)
  # Check to avoid overwriting files by mistake
  if (file.exists(paste(filename, ".##h", sep = ""))) {
    overwrite <- utils::askYesNo(paste("There is already a file called ", 
                                       object_name, 
                                       ".##h here. Do you want to overwrite it?", 
                                       sep = ""))
    if (overwrite == FALSE | is.na(overwrite)) {
      snet_abort("Writing aborted by user.")
    }
  }
  mat <- as_matrix(.data)
  # start with UCINET header file:
  UCINET.header <- file(paste(filename, ".##h", sep = ""), "wb")
  writeBin(5L, UCINET.header, size = 1)
  writeBin(charToRaw("V"), UCINET.header, size = 1)
  writeBin(charToRaw("6"), UCINET.header, size = 1)
  writeBin(charToRaw("4"), UCINET.header, size = 1)
  writeBin(charToRaw("0"), UCINET.header, size = 1)
  writeBin(charToRaw("4"), UCINET.header, size = 1)
  year <- as.integer(substr(Sys.Date(), 3, 4))
  writeBin(year, UCINET.header, size = 2)
  month <- as.integer(substr(Sys.Date(), 6, 7))
  writeBin(month, UCINET.header, size = 2)
  day <- as.integer(substr(Sys.Date(), 9, 10))
  writeBin(day, UCINET.header, size = 2)
  dow <- which(c(
    "Mon",
    "Tue",
    "Wed",
    "Thu",
    "Fri",
    "Sat",
    "Sun"
  ) == substr(date(), 1, 3))
  writeBin(dow, UCINET.header, size = 2)
  writeBin(3L, UCINET.header, size = 2)
  # labtype, unused in V6404 files
  writeBin(7L, UCINET.header, size = 1) # infile.dt = 7 'longintdt'
  writeBin(2L, UCINET.header, size = 2) # ndim = 2 for matrix
  writeBin(ncol(mat), UCINET.header, size = 4) # number of columns of matrix
  writeBin(nrow(mat), UCINET.header, size = 4) # number of rows of matrix
  writeBin(nchar(name), UCINET.header, size = 1) # length of matrix name
  if (nchar(name) > 0) {
    for (i in 1:nchar(name)) {
      writeBin(charToRaw(substr(name, i, i)), UCINET.header, size = 1)
    }
  }
  # Deal with column names of adjacency matrix
  labc <- colnames(mat)
  # Encoding(labc) <- "UTF-8"
  if (!is.null(labc)) {
    if (length(table(labc)) != length(labc)) {
      labc <- NULL
      warning("non-unique column labels, all column labels are dropped")
    }
  }
  writeBin(!is.null(labc), UCINET.header, size = 1)
  # Deal with column names of adjacency matrix
  labr <- rownames(mat)
  # Encoding(labr) <- "UTF-8"
  if (!is.null(labr)) {
    if (length(table(labr)) != length(labr)) {
      labr <- NULL
      warning("non-unique row labels, all row labels are dropped")
    }
  }
  writeBin(!is.null(labr), UCINET.header, size = 1)
  # Write node names of columns
  if (!is.null(labc)) {
    for (i in seq_len(ncol(mat))) {
      writeBin(as.integer(2 * nchar(labc[i])), UCINET.header, size = 2)
      for (let in seq_len(nchar(labc[i]))) {
        writeBin(charToRaw(substr(labc[i], let, let)),
                 UCINET.header,
                 size = 1
        )
        writeBin(raw(1), UCINET.header, size = 1)
      }
    }
  }
  # Write node names of rows
  if (!is.null(labr)) {
    for (i in seq_len(nrow(mat))) {
      writeBin(as.integer(2 * nchar(labr[i])), UCINET.header, size = 2)
      for (let in seq_len(nchar(labr[i]))) {
        writeBin(charToRaw(substr(labr[i], let, let)),
                 UCINET.header,
                 size = 1
        )
        writeBin(raw(1), UCINET.header, size = 1)
      }
    }
  }
  close(UCINET.header)
  # continue with UCINET data file: --> Write the actual matrix
  UCINET.data <- file(paste(filename, ".##d", sep = ""), "wb")
  snet_success("Writing to {.file {filename}}")
  for (i in seq_along(mat)) {
    writeBin(t(mat)[i], UCINET.data, size = 4, endian = "little")
  }
  close(UCINET.data)
}

#' @rdname make_write
#' @importFrom igraph write_graph
#' @export
write_graphml <- function(.data,
                          filename,
                          # name,
                          ...) {
  # if (missing(name)) name <- deparse(substitute(.data))
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".graphml")
    snet_success("Writing to {.file {filename}}")
  } 
  if(!grepl("\\.graphml$", filename)) filename <- paste0(filename, ".graphml")
  igraph::write_graph(.encode_graph_attrs(as_igraph(.data), "GraphML"),
                      filename,
                      format = "graphml")
}

#' @rdname make_write
#' @importFrom igraph write_graph
#' @export
write_gml <- function(.data,
                      filename,
                      ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".gml")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.gml$", filename, ignore.case = TRUE)) filename <- paste0(filename, ".gml")
  g <- as_igraph(.data)
  # The GML format keeps 'directed' for the network's own directedness, which
  # the file already records. A network whose layers differ in direction
  # names each, which the file does not record, so that is kept under another
  # name for `read_gml()` to restore. Otherwise the attribute is dropped,
  # rather than left for igraph's writer to warn that it ignored.
  if("directed" %in% igraph::graph_attr_names(g)) {
    dir <- igraph::graph_attr(g, "directed")
    if(length(dir) > 1 || !is.null(names(dir)))
      g <- igraph::set_graph_attr(g, "snetdirected", dir)
    g <- igraph::delete_graph_attr(g, "directed")
  }
  g <- .encode_graph_attrs(g, "GML")
  # igraph's GML writer warns when converting logical attributes to numeric;
  # convert them ourselves first so the export is silent, and record which
  # they were, so that `read_gml()` can make them logical again.
  lgl_graph <- Filter(function(a) is.logical(igraph::graph_attr(g, a)),
                      igraph::graph_attr_names(g))
  for(a in lgl_graph)
    igraph::graph_attr(g, a) <- as.integer(igraph::graph_attr(g, a))
  if(length(lgl_graph))
    g <- igraph::set_graph_attr(g, "snetlogicalgraph", .encode_one(lgl_graph))
  lgl_nodes <- Filter(function(a) is.logical(igraph::vertex_attr(g, a)),
                      igraph::vertex_attr_names(g))
  lgl_ties <- Filter(function(a) is.logical(igraph::edge_attr(g, a)),
                     igraph::edge_attr_names(g))
  for(a in lgl_nodes)
    igraph::vertex_attr(g, a) <- as.integer(igraph::vertex_attr(g, a))
  for(a in lgl_ties)
    igraph::edge_attr(g, a) <- as.integer(igraph::edge_attr(g, a))
  if(length(lgl_nodes))
    g <- igraph::set_graph_attr(g, "snetlogicalnodes",
                                .encode_one(lgl_nodes))
  if(length(lgl_ties))
    g <- igraph::set_graph_attr(g, "snetlogicalties", .encode_one(lgl_ties))
  igraph::write_graph(g,
                      filename,
                      format = "gml",
                      id = seq_len(igraph::vcount(g)) - 1)
}

#' @rdname make_write
#' @export
write_gdf <- function(.data,
                      filename,
                      ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".gdf")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.gdf$", filename, ignore.case = TRUE)) filename <- paste0(filename, ".gdf")
  g <- as_igraph(.data)
  ids <- node_labels(g)
  nodes <- data.frame(name = ids)
  edges <- as.data.frame(igraph::as_edgelist(g, names = FALSE))
  edges <- data.frame(node1 = ids[edges[,1]],
                      node2 = ids[edges[,2]])
  node_header <- "nodedef>name VARCHAR"
  edge_header <- "edgedef>node1 VARCHAR,node2 VARCHAR"
  writeLines(c(node_header,
              apply(nodes, 1, paste, collapse = ","),
              edge_header,
              apply(edges, 1, paste, collapse = ",")),
            filename)
}

#' @rdname make_write
#' @export
write_gexf <- function(.data,
                       filename,
                       ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".gexf")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.gexf$", filename, ignore.case = TRUE))
    filename <- paste0(filename, ".gexf")
  snet_requires("xml2")
  g <- as_igraph(.data)
  ids <- as.character(seq_len(igraph::vcount(g)) - 1)
  el <- igraph::as_edgelist(g, names = FALSE)
  # These are written as visualisation elements and as times instead,
  # so they are not also declared as attributes.
  # An attribute the format cannot hold, such as a colour R does not know,
  # is declared as an ordinary attribute rather than dropped.
  viz <- .gexf_vizable(g)
  nodeatts <- setdiff(igraph::vertex_attr_names(g),
                      c("name", viz, "start", "end"))
  tieatts <- setdiff(igraph::edge_attr_names(g), c("weight", "start", "end"))
  dynamic <- any(c("start", "end") %in% c(igraph::vertex_attr_names(g),
                                          igraph::edge_attr_names(g)))
  doc <- xml2::xml_new_root("gexf", version = "1.2",
                            xmlns = "http://www.gexf.net/1.2draft",
                            "xmlns:viz" = "http://www.gexf.net/1.2draft/viz")
  meta <- xml2::xml_add_child(doc, "meta",
                              lastmodifieddate = format(Sys.Date()))
  xml2::xml_add_child(meta, "creator", "manynet")
  # GEXF describes a network in its meta element, which is where its name goes.
  gname <- .info_of(.data)$name
  if (is.character(gname) && length(gname) == 1 && nzchar(gname))
    xml2::xml_add_child(meta, "description", gname)
  graph <- xml2::xml_add_child(doc, "graph",
                               mode = if(dynamic) "dynamic" else "static",
                               defaultedgetype = if(is_directed(g))
                                 "directed" else "undirected")
  if(dynamic) xml2::xml_set_attr(graph, "timeformat", "double")
  .gexf_declare(graph, g, nodeatts, "node")
  .gexf_declare(graph, g, tieatts, "edge")
  nodesxml <- xml2::xml_add_child(graph, "nodes")
  nodevals <- .gexf_strings(g, nodeatts, "node")
  labs <- if(is_labelled(g)) node_labels(g) else NULL
  for (i in seq_along(ids)) {
    nd <- xml2::xml_add_child(nodesxml, "node", id = ids[i])
    if(!is.null(labs)) xml2::xml_set_attr(nd, "label", labs[i])
    .gexf_write_when(nd, g, i, "node")
    .gexf_write_values(nd, nodevals, i)
    .gexf_write_viz(nd, g, i, viz)
  }
  edgesxml <- xml2::xml_add_child(graph, "edges")
  tievals <- .gexf_strings(g, tieatts, "edge")
  weights <- if(is_weighted(g))
    as.character(igraph::edge_attr(g, "weight")) else NULL
  for (i in seq_len(nrow(el))) {
    ed <- xml2::xml_add_child(edgesxml, "edge", id = as.character(i - 1),
                              source = ids[el[i, 1]], target = ids[el[i, 2]])
    if(!is.null(weights)) xml2::xml_set_attr(ed, "weight", weights[i])
    .gexf_write_when(ed, g, i, "edge")
    .gexf_write_values(ed, tievals, i)
  }
  xml2::write_xml(doc, filename)
}

.gexf_attr <- function(g, class, a) {
  if(class == "node") igraph::vertex_attr(g, a) else igraph::edge_attr(g, a)
}

.gexf_declare <- function(graph, g, atts, class) {
  if(length(atts) == 0) return(invisible(NULL))
  blk <- xml2::xml_add_child(graph, "attributes", class = class)
  for (a in atts) {
    v <- .gexf_attr(g, class, a)
    xml2::xml_add_child(blk, "attribute", id = a, title = a,
                        type = if(is.logical(v)) "boolean" else
                          if(is.integer(v)) "integer" else
                            if(is.numeric(v)) "double" else "string")
  }
}

.gexf_strings <- function(g, atts, class) {
  out <- lapply(atts, function(a) {
    v <- .gexf_attr(g, class, a)
    if(is.logical(v)) tolower(as.character(v)) else as.character(v)
  })
  stats::setNames(out, atts)
}

.gexf_write_values <- function(el, vals, i) {
  used <- names(vals)[vapply(vals, function(v) !is.na(v[i]), logical(1))]
  if(length(used) == 0) return(invisible(NULL))
  av <- xml2::xml_add_child(el, "attvalues")
  for (a in used)
    xml2::xml_add_child(av, "attvalue", "for" = a, value = vals[[a]][i])
}

.gexf_write_when <- function(el, g, i, class) {
  for (w in c("start", "end")) {
    v <- .gexf_attr(g, class, w)
    if(is.null(v) || is.na(v[i])) next
    xml2::xml_set_attr(el, w, as.character(v[i]))
  }
}

# The red, green, and blue values a colour gives, or NA where it gives none.
# Only hexadecimal colours are read, since these are what the format holds and
# what `read_gexf()` returns. A colour named some other way is written as an
# ordinary attribute instead, which reads back unchanged.
# An eight digit colour is left to that path too, since a `<viz:color>` holds
# no alpha value and so would drop it.
.hex2rgb <- function(x) {
  out <- matrix(NA_integer_, nrow = 3, ncol = length(x))
  ok <- !is.na(x) & grepl("^#([0-9A-Fa-f]{3}|[0-9A-Fa-f]{6})$", x)
  if(any(ok)) {
    hex <- sub("^#", "", x[ok])
    short <- nchar(hex) == 3L
    if(any(short)) hex[short] <- paste0(substr(hex[short], 1, 1),
                                        substr(hex[short], 1, 1),
                                        substr(hex[short], 2, 2),
                                        substr(hex[short], 2, 2),
                                        substr(hex[short], 3, 3),
                                        substr(hex[short], 3, 3))
    out[, ok] <- vapply(hex, function(h)
      strtoi(substring(h, c(1, 3, 5), c(2, 4, 6)), 16L), integer(3))
  }
  out
}

# The attributes the visualisation elements can hold: positions and sizes must
# be numeric, and colours must be hexadecimal. Any other attribute of the same
# name is left to be declared as an ordinary attribute instead.
.gexf_vizable <- function(g) {
  out <- character(0)
  for (w in c("x", "y", "z", "size")) {
    v <- igraph::vertex_attr(g, w)
    if(!is.null(v) && is.numeric(v)) out <- c(out, w)
  }
  col <- igraph::vertex_attr(g, "color")
  if(!is.null(col) && !anyNA(.hex2rgb(col[!is.na(col)])[1, ]))
    out <- c(out, "color")
  out
}

.gexf_write_viz <- function(el, g, i, viz) {
  pos <- lapply(c("x", "y", "z"), function(w)
    if(w %in% viz) igraph::vertex_attr(g, w)[i] else numeric(0))
  names(pos) <- c("x", "y", "z")
  if(!all(vapply(pos, function(v) length(v) == 0 || is.na(v), logical(1)))) {
    # The format expects a position to give both x and y,
    # so a missing coordinate is written as zero rather than left out.
    if(length(pos$z) == 0 || is.na(pos$z)) pos$z <- NULL
    pos <- lapply(pos, function(v)
      if(length(v) == 0 || is.na(v)) "0" else as.character(v))
    do.call(xml2::xml_add_child, c(list(el, "viz:position"), pos))
  }
  size <- if("size" %in% viz) igraph::vertex_attr(g, "size") else NULL
  if(!is.null(size) && !is.na(size[i]))
    xml2::xml_add_child(el, "viz:size", value = as.character(size[i]))
  col <- if("color" %in% viz) igraph::vertex_attr(g, "color") else NULL
  if(!is.null(col) && !is.na(col[i])) {
    rgb <- .hex2rgb(col[i])
    if(!is.na(rgb[1]))
      xml2::xml_add_child(el, "viz:color", r = as.character(rgb[1]),
                          g = as.character(rgb[2]), b = as.character(rgb[3]))
  }
}

#' @rdname make_write
#' @export
write_dynetml <- function(.data,
                          filename,
                          ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".xml")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.xml$", filename, ignore.case = TRUE)) filename <- paste0(filename, ".xml")
  snet_requires("xml2")
  g <- as_igraph(.data)
  ids <- node_labels(g)
  el <- igraph::as_edgelist(g, names = FALSE)
  doc <- xml2::xml_new_root("DynamicNetwork")
  # A meta-network is named by its id, and holds properties, as a node does,
  # where the rest of the network's information is written.
  info <- .info_of(.data)
  metanetwork <- xml2::xml_add_child(doc, "MetaNetwork",
                                     id = if (is.character(info$name))
                                       info$name[1] else "network")
  .dynetml_write_properties(metanetwork, info[setdiff(names(info),
                                                      c("name", "directed"))])
  nodesxml <- xml2::xml_add_child(metanetwork, "nodes")
  nodeclass <- xml2::xml_add_child(nodesxml, "nodeclass",
                                   type = "agent", id = "agent")
  for (id in ids) xml2::xml_add_child(nodeclass, "node", id = id)
  networksxml <- xml2::xml_add_child(metanetwork, "networks")
  networkxml <- xml2::xml_add_child(networksxml, "network",
                                    id = "network",
                                    sourceType = "agent", targetType = "agent",
                                    isDirected = tolower(as.character(is_directed(g))))
  for (i in seq_len(nrow(el))) {
    xml2::xml_add_child(networkxml, "edge",
                        source = ids[el[i, 1]],
                        target = ids[el[i, 2]],
                        value = "1")
  }
  xml2::write_xml(doc, filename)
}

# GeoJSON ####

#' @rdname make_read
#' @param junctions Whether to keep only the junctions and ends of the lines
#'   as nodes, joining the lines that meet at a node where nothing else does.
#'   By default TRUE.
#'   Use FALSE to keep every line in the file as a tie of its own.
#' @param tolerance How far apart two ends of lines can be and still be read
#'   as the same node, in the units of the file's coordinates.
#'   By default 0, so that only ends at the very same position are one node.
#'   Surveyed or digitised lines seldom meet at the very same position,
#'   so a small tolerance, say a metre, often recovers a better connected network.
#' @export
read_geojson <- function(file = file.choose(), junctions = TRUE,
                         tolerance = 0) {
  if(missing(file)) snet_success("Executing: read_geojson('{file}')")
  if(!grepl("\\.(geo)?json$", file, ignore.case = TRUE))
    file <- paste0(file, ".geojson")
  snet_requires("jsonlite")
  gj <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  feats <- .geojson_features(gj)
  kinds <- vapply(feats, function(f) {
    kind <- f$geometry$type
    if(is.null(kind)) NA_character_ else kind
  }, character(1))
  lines <- .geojson_parts(feats, kinds, "LineString", "MultiLineString")
  short <- vapply(lines$coords, nrow, integer(1)) < 2
  lines <- list(feature = lines$feature[!short], coords = lines$coords[!short])
  points <- .geojson_parts(feats, kinds, "Point", "MultiPoint")
  if(length(lines$coords) == 0)
    snet_abort(c("No lines found in {.file {file}}.",
                 "i" = paste("A network is read from the 'LineString' and",
                             "'MultiLineString' features of a GeoJSON file.")))
  dropped <- sum(!kinds %in% c("LineString", "MultiLineString",
                               "Point", "MultiPoint")) + sum(short)
  if(dropped > 0)
    snet_warn(paste("Dropped {dropped} feature{?s} that {?is/are} neither",
                    "a line nor a point."))

  # A file that declares no coordinate reference system holds longitudes and
  # latitudes, as does one that declares the system that names those.
  # The Mercator projections stretch distances the further they are from the
  # equator, so their lengths are measured on the globe too.
  crs <- gj$crs$properties$name
  system <- if(is.null(crs) || grepl("CRS84|EPSG:+4326$", crs)) "globe" else
    if(grepl("EPSG:+3395$", crs)) "mercator" else
      if(grepl("EPSG:+(3857|900913)$", crs)) "webmercator" else "plane"

  # The nodes are the points and the two ends of every line. Points come first
  # so that a file of points and the lines between them, such as
  # `write_geojson()` writes, is read with its nodes in the order it gives.
  nlines <- length(lines$coords)
  npoints <- length(points$coords)
  pad <- function(pos) c(pos, NA)[1:3]
  ends <- vapply(lines$coords, function(m) c(pad(m[1,]), pad(m[nrow(m),])),
                 numeric(6))
  pos <- rbind(matrix(vapply(points$coords, function(m) pad(m[1,]),
                             numeric(3)), ncol = 3, byrow = TRUE),
               matrix(ends, ncol = 3, byrow = TRUE))
  key <- if(tolerance > 0) round(pos[,1:2, drop = FALSE] / tolerance) else
    pos[,1:2, drop = FALSE]
  key <- paste(key[,1], key[,2])
  id <- match(key, unique(key))
  first <- !duplicated(key)
  nodes <- dplyr::tibble(x = pos[first,1], y = pos[first,2])
  if(!all(is.na(pos[,3]))) nodes$z <- pos[first,3]

  # A point describes the node at its position
  placed <- id[seq_len(npoints)]
  described <- .json_properties(lapply(feats[points$feature],
                                          `[[`, "properties"))
  for(var in setdiff(names(described), names(nodes))) {
    nodes[[var]] <- rep(described[[var]][NA_integer_], nrow(nodes))
    nodes[[var]][placed[!duplicated(placed)]] <-
      described[[var]][!duplicated(placed)]
  }

  ties <- .json_properties(lapply(feats[lines$feature], `[[`, "properties"))
  clash <- names(ties) %in% c("from", "to")
  names(ties)[clash] <- paste0(names(ties)[clash], ".1")
  ties <- dplyr::bind_cols(
    dplyr::tibble(from = id[npoints + seq(1, 2 * nlines, by = 2)],
                  to = id[npoints + seq(2, 2 * nlines, by = 2)]),
    ties)
  # A length the file gives is the length of the line as it was surveyed,
  # which a file that draws its lines straight could not otherwise return
  if(!is.numeric(ties[["length"]]))
    ties$length <- vapply(lines$coords, .geojson_length, numeric(1),
                          system = system)
  if(junctions) {
    joined <- .geojson_join(nodes, ties, protect = unique(placed))
    nodes <- joined$nodes
    ties <- joined$ties
  }
  snet_minor_info("Read {nrow(nodes)} node{?s} and {nrow(ties)} tie{?s}.")
  info <- list(name = if(is.character(gj$name)) gj$name else
    sub("\\.(geo)?json$", "", basename(file), ignore.case = TRUE),
    directed = FALSE)
  if(!is.null(crs)) info$crs <- crs
  out <- make_stocnet(info = info, nodes = nodes, ties = ties)
  # The rest of the information is added after the network is made, so that
  # an element that does not fit the network as read is dropped, not refused.
  for(k in setdiff(names(gj$metadata), names(info))) {
    v <- .decode_value(gj$metadata[[k]])
    out$info[[k]] <- if(k == "date" && is.integer(v)) as.numeric(v) else v
  }
  .conform_info(out)
}

# The features of a GeoJSON object, whichever of the forms it takes: a
# collection of features, a single feature, or a geometry with no properties.
.geojson_features <- function(gj) {
  switch(as.character(gj$type)[1],
         FeatureCollection = gj$features,
         Feature = list(gj),
         GeometryCollection = lapply(gj$geometries,
                                     function(g) list(geometry = g)),
         list(list(geometry = gj)))
}

# The parts of the features of a kind, each as a matrix of positions, and the
# feature each part belongs to. A 'Multi' geometry holds several parts, which
# share the properties of their feature.
.geojson_parts <- function(feats, kinds, single, multi) {
  idx <- which(kinds %in% c(single, multi))
  geoms <- lapply(idx, function(i) {
    coords <- feats[[i]]$geometry$coordinates
    if(kinds[i] == single) list(coords) else coords
  })
  coords <- lapply(unlist(geoms, recursive = FALSE), function(part) {
    if(length(part) == 0) return(matrix(numeric(0), ncol = 2))
    if(!is.list(part[[1]])) return(matrix(unlist(part), nrow = 1))
    matrix(unlist(part), ncol = length(part[[1]]), byrow = TRUE)
  })
  list(feature = rep(idx, lengths(geoms)), coords = coords)
}

# The properties of features, or the attributes of the records of any other
# JSON file, as a table with a row for each. A property a feature lacks is
# missing, and one that holds more than a single value is kept as the JSON
# that records it.
.json_properties <- function(props) {
  vars <- unique(unlist(lapply(props, names)))
  if(length(vars) == 0) return(dplyr::tibble(.rows = length(props)))
  out <- lapply(vars, function(var) {
    vals <- lapply(props, `[[`, var)
    vals[lengths(vals) == 0] <- NA
    nested <- lengths(vals) > 1 | vapply(vals, is.list, logical(1))
    vals[nested] <- lapply(vals[nested], function(val)
      as.character(jsonlite::toJSON(val, auto_unbox = TRUE)))
    unlist(vals)
  })
  names(out) <- vars
  dplyr::as_tibble(out)
}

# The length of a line: along the plane in the units of its coordinates,
# or in metres along the great circles between longitudes and latitudes,
# which the coordinates of a Mercator projection are first returned to.
.geojson_length <- function(m, system) {
  if(system == "plane") return(sum(sqrt(diff(m[,1])^2 + diff(m[,2])^2)))
  if(system == "globe") {
    lon <- m[,1] * pi / 180
    lat <- m[,2] * pi / 180
  } else {
    # the equatorial radius of the WGS 84 ellipsoid, which both projections use
    lon <- m[,1] / 6378137
    scaled <- exp(-m[,2] / 6378137)
    lat <- pi / 2 - 2 * atan(scaled)
    # World Mercator projects from the ellipsoid, and so has no closed inverse
    if(system == "mercator") {
      ecc <- 0.0818191908426215
      for(i in 1:6)
        lat <- pi / 2 - 2 * atan(scaled * ((1 - ecc * sin(lat)) /
                                             (1 + ecc * sin(lat)))^(ecc / 2))
    }
  }
  a <- sin(diff(lat) / 2)^2 +
    cos(lat[-length(lat)]) * cos(lat[-1]) * sin(diff(lon) / 2)^2
  sum(2 * 6371008.8 * asin(pmin(1, sqrt(a))))
}

# Joins the ties that meet at a node where nothing else does, so that the
# nodes left are the junctions and the ends of the lines.
# A node described by a point (`protect`) is kept, since it is a place and not
# merely where a line was divided.
.geojson_join <- function(nodes, ties, protect) {
  n <- nrow(nodes)
  m <- nrow(ties)
  ends <- c(ties$from, ties$to)
  tie <- rep(seq_len(m), 2)
  through <- tabulate(ends, n) == 2
  through[protect] <- FALSE
  through[ties$from[ties$from == ties$to]] <- FALSE
  if(!is.numeric(ties[["segments"]])) ties$segments <- rep(1L, m)
  if(!any(through)) return(list(nodes = nodes, ties = ties))

  # The two ties at each such node belong to one chain
  at <- through[ends]
  pairs <- matrix(tie[at][order(ends[at])], nrow = 2)
  chain <- igraph::components(igraph::make_graph(as.vector(pairs), n = m,
                                                 directed = FALSE))$membership
  chain <- match(chain, unique(chain))
  nchain <- max(chain)
  # A ring that no other line meets has no end, so one of its nodes is kept
  rings <- which(tabulate(chain[tie][!at], nchain) == 0)
  if(length(rings)) {
    inring <- chain[tie] %in% rings
    through[tapply(ends[inring], chain[tie][inring], min)] <- FALSE
    at <- through[ends]
  }
  # The ends of a chain are the two ends of its ties at nodes that are kept
  ec <- chain[tie][!at]
  en <- ends[!at][order(ec)]
  ec <- sort(ec)
  from <- en[!duplicated(ec)]
  to <- en[duplicated(ec)]

  size <- tabulate(chain, nchain)
  multi <- size > 1
  lead <- which(!duplicated(chain))
  len <- ties$length
  out <- list(from = from, to = to)
  for(var in setdiff(names(ties), c("from", "to", "length", "segments"))) {
    val <- ties[[var]]
    res <- val[lead]
    if(is.numeric(val)) {
      # the mean along the chain, each tie counting for as much as its length
      ok <- !is.na(val)
      known <- rowsum(as.numeric(ok), chain)
      along <- rowsum(ifelse(ok, len, 0), chain)
      agg <- ifelse(along > 0, rowsum(ifelse(ok, val * len, 0), chain) / along,
                    rowsum(ifelse(ok, val, 0), chain) / known)
      agg[known == 0] <- NA
      res <- as.numeric(res)
      res[multi] <- agg[multi]
    } else {
      # the value the chain shares, or each of the values it takes
      inmulti <- multi[chain] & !is.na(val)
      vm <- val[inmulti]
      cm <- chain[inmulti]
      distinct <- !duplicated(data.frame(cm, vm))
      vm <- vm[distinct]
      cm <- cm[distinct]
      res[multi] <- NA
      res[cm[!duplicated(cm)]] <- vm[!duplicated(cm)]
      if(anyDuplicated(cm)) {
        res <- as.character(res)
        each <- tapply(as.character(vm), cm, paste, collapse = "; ")
        res[as.integer(names(each))] <- each
      }
    }
    out[[var]] <- res
  }
  out$length <- as.vector(rowsum(len, chain))
  out$segments <- as.vector(rowsum(ties$segments, chain))
  kept <- !through
  out$from <- cumsum(kept)[out$from]
  out$to <- cumsum(kept)[out$to]
  list(nodes = nodes[kept, , drop = FALSE], ties = dplyr::as_tibble(out))
}

#' @rdname make_write
#' @export
write_geojson <- function(.data,
                          filename,
                          ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".geojson")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.(geo)?json$", filename, ignore.case = TRUE))
    filename <- paste0(filename, ".geojson")
  snet_requires("jsonlite")
  pos <- .node_coordinates(.data)
  if(is.null(pos))
    snet_abort(c("Only a spatial network can be written as GeoJSON.",
                 "i" = paste("Add the positions of the nodes as 'x' and 'y',",
                             "or 'lon' and 'lat', with {.fn mutate_nodes}.")))
  net <- as_stocnet(.data)
  xyz <- cbind(pos$x, pos$y, pos$z)
  where <- lapply(seq_len(nrow(xyz)), function(i) {
    at <- xyz[i,]
    if(anyNA(at[1:2])) NULL else at[!is.na(at)]
  })
  nowhere <- lengths(where) == 0
  if(any(nowhere))
    snet_warn(paste("Dropped {sum(nowhere)} node{?s} with no position,",
                    "and any ties to {?it/them}."))
  records <- function(tbl) {
    if(is.null(tbl) || ncol(tbl) == 0) return(NULL)
    tbl[] <- lapply(tbl, function(col) if(is.factor(col)) as.character(col) else col)
    unname(do.call(Map, c(list(f = function(...) list(...)), as.list(tbl))))
  }
  feature <- function(kind, coords, props) {
    lapply(seq_along(coords), function(i)
      list(type = "Feature",
           properties = if(is.null(props)) NULL else props[[i]],
           geometry = list(type = kind, coordinates = coords[[i]])))
  }
  places <- records(net$nodes[setdiff(names(net$nodes), pos$vars)])
  feats <- feature("Point", where[!nowhere], places[!nowhere])
  ties <- net$ties
  if(!is.null(ties) && nrow(ties) > 0) {
    ties <- ties[!nowhere[ties$from] & !nowhere[ties$to], , drop = FALSE]
    feats <- c(feats, feature(
      "LineString",
      Map(function(from, to) list(where[[from]], where[[to]]),
          ties$from, ties$to),
      records(ties[setdiff(names(ties), c("from", "to"))])))
  }
  out <- list(type = "FeatureCollection")
  if(!is.null(net$info$name)) out$name <- net$info$name
  if(!is.null(net$info$crs))
    out$crs <- list(type = "name", properties = list(name = net$info$crs))
  # GeoJSON allows members of its own beside the features, so the rest of the
  # network's information is written in one, as `write_hif()` writes it.
  # A value with several elements, or with names, is encoded as one string.
  rest <- net$info[setdiff(names(net$info), c("name", "crs", "directed"))]
  rest <- rest[vapply(rest, function(v) is.atomic(v) && length(v) > 0, logical(1))]
  if(length(rest))
    out$metadata <- lapply(rest, function(v)
      if(length(v) == 1 && is.null(names(v))) v else .encode_value(v))
  out$features <- feats
  writeLines(enc2utf8(jsonlite::toJSON(out, auto_unbox = TRUE, digits = NA,
                                       null = "null", na = "null")),
             filename, useBytes = TRUE)
}

# HIF ####

#' @rdname make_read
#' @references
#' Coll, Martín, Cliff A. Joslyn, Nicholas W. Landry, Quintino Francesco Lotito,
#' Audun Myers, Joshua Pickard, Brenda Praggastis, and Przemysław Szufel. 2025.
#' "HIF: The hypergraph interchange format for higher-order networks".
#' _Network Science_ 13: e21.
#' \doi{10.1017/nws.2025.10018}
#' @export
read_hif <- function(file = file.choose()) {
  if(missing(file)) snet_success("Executing: read_hif('{file}')")
  if(!grepl("\\.json$", file, ignore.case = TRUE)) file <- paste0(file, ".json")
  snet_requires("jsonlite")
  hif <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  if(!is.list(hif) || !"incidences" %in% names(hif))
    snet_abort("{.file {file}} is not a HIF file, which must list the",
               "{.field incidences} of nodes in hyperedges.")
  type <- hif[["network-type"]] %||% "undirected"
  inc <- hif$incidences
  ids <- function(records, id)
    vapply(records, function(r) as.character(r[[id]]), character(1))
  # A node or a hyperedge need not be listed apart from its incidences, and
  # may be listed there more than once, in which case the first record is read.
  nodes <- .hif_records(hif$nodes, "node", unique(ids(inc, "node")))
  edges <- .hif_records(hif$edges, "edge", unique(ids(inc, "edge")))
  inc <- inc[!duplicated(paste(ids(inc, "edge"), ids(inc, "node"),
                               vapply(inc, function(r) r$direction %||% "",
                                      character(1)), sep = "\r"))]
  part <- factor(ids(inc, "edge"), levels = edges$label)
  parts <- function(x) unname(split(x, part))
  ties <- dplyr::tibble(from = NA_integer_, to = NA_integer_,
                        with = parts(match(ids(inc, "node"), nodes$label)))
  ties <- dplyr::bind_cols(ties, edges)
  held <- function(field, empty) vapply(inc, function(r)
    r[[field]] %||% empty, empty)
  if(any(vapply(inc, function(r) !is.null(r$weight), logical(1))))
    ties$with_weight <- parts(held("weight", NA_real_))
  side <- c(tail = "from", head = "to")[held("direction", NA_character_)]
  if(!all(is.na(side))) ties$with_direction <- parts(unname(side))
  attrs <- .json_properties(lapply(inc, `[[`, "attrs"))
  for(col in setdiff(names(attrs), c("weight", "direction")))
    ties[[paste0("with_", col)]] <- parts(attrs[[col]])
  # Identifiers that count the nodes or the hyperedges from one name nothing,
  # so they are read as positions and not as labels.
  nodes <- nodes[order(.hif_positions(nodes$label)), , drop = FALSE]
  if(.hif_counted(nodes$label)){
    ties$with <- lapply(ties$with, function(x) as.integer(nodes$label)[x])
    nodes$label <- NULL
  }
  if(.hif_counted(ties$label)) ties$label <- NULL
  info <- hif$metadata %||% list()
  names(info) <- gsub("-", "_", names(info))
  names(info)[names(info) == "title"] <- "name"
  names(info)[names(info) == "collection_date"] <- "date"
  # JSON has one type for numbers, so a year written as 1936 reads as an integer.
  if(is.integer(info$date)) info$date <- as.numeric(info$date)
  info$directed <- type == "directed"
  if(type == "asc") info$simplicial <- TRUE
  snet_minor_info("Read {nrow(nodes)} node{?s} and {nrow(ties)} hyperedge{?s}.")
  make_stocnet(info = info, nodes = nodes, ties = ties)
}

# The records of the nodes or of the hyperedges of a HIF file as a table, with
# a row for each one that is listed or that an incidence names. Each record
# holds an identifier, perhaps a weight, and perhaps further attributes.
.hif_records <- function(records, id, named) {
  listed <- vapply(records, function(r) as.character(r[[id]]), character(1))
  records <- records[!duplicated(listed)]
  listed <- unique(listed)
  out <- dplyr::tibble(label = c(listed, setdiff(named, listed)))
  weight <- vapply(records, function(r) as.numeric(r$weight %||% NA),
                   numeric(1))
  attrs <- .json_properties(lapply(records, `[[`, "attrs"))
  # an attribute named as a column of the ties is would be mistaken for it
  clash <- names(attrs) %in% c("label", "weight", "from", "to", "with")
  names(attrs)[clash] <- paste0(names(attrs)[clash], ".1")
  listed <- dplyr::bind_cols(dplyr::tibble(.rows = length(listed)), attrs)
  if(!all(is.na(weight))) listed$weight <- weight
  dplyr::bind_cols(out, listed[c(seq_len(nrow(listed)),
                                 rep(NA, nrow(out) - nrow(listed))), ,
                               drop = FALSE])
}

# Whether identifiers do no more than count from one, and the order they
# count in, which is the order they are listed in where they do not.
.hif_counted <- function(ids) {
  length(ids) > 0 && !anyNA(suppressWarnings(as.integer(ids))) &&
    setequal(ids, as.character(seq_along(ids)))
}

.hif_positions <- function(ids) {
  if(.hif_counted(ids)) as.integer(ids) else seq_along(ids)
}

#' @rdname make_write
#' @export
write_hif <- function(.data,
                      filename,
                      ...) {
  if (missing(filename)){
    filename <- paste0(getwd(), "/", deparse(substitute(.data)), ".json")
    snet_success("Writing to {.file {filename}}")
  }
  if(!grepl("\\.json$", filename, ignore.case = TRUE))
    filename <- paste0(filename, ".json")
  snet_requires("jsonlite")
  net <- .dyads_to_hyper(to_hypergraph(as_stocnet(.data)))
  nodes <- net$nodes
  ties <- net$ties
  n <- net_nodes(net)
  wcols <- .with_cols(ties)
  node_ids <- nodes[["label"]] %||% seq_len(n)
  edge_ids <- ties[["label"]] %||% seq_len(nrow(ties))
  # A record lists what it has a value for, since the format takes a missing
  # weight or attribute to be one that is left out.
  record <- function(table, i, id, key) {
    out <- stats::setNames(list(id), key)
    if(is.numeric(table[["weight"]]) && !is.na(table$weight[i]))
      out$weight <- table$weight[i]
    attrs <- .hif_values(table[i, setdiff(names(table),
                                          c("label", "weight", "from", "to",
                                            "with", wcols)), drop = FALSE])
    if(length(attrs)) out$attrs <- attrs
    out
  }
  out <- list(`network-type` = if(isTRUE(net$info$simplicial)) "asc" else
    if(is_directed(net)) "directed" else "undirected")
  info <- net$info[setdiff(names(net$info), c("directed", "simplicial"))]
  if(length(info)){
    names(info)[names(info) == "name"] <- "title"
    names(info)[names(info) == "date"] <- "collection-date"
    names(info) <- gsub("_", "-", names(info))
    out$metadata <- lapply(info, function(x)
      if(is.list(x) || is.numeric(x) || is.logical(x)) x else as.character(x))
  }
  out$incidences <- unlist(lapply(seq_len(nrow(ties)), function(e) {
    lapply(seq_along(ties$with[[e]]), function(k) {
      rec <- list(edge = edge_ids[e], node = node_ids[ties$with[[e]][k]])
      held <- lapply(stats::setNames(wcols, sub("^with_", "", wcols)),
                     function(col) ties[[col]][[e]][k])
      held <- held[!vapply(held, function(x) is.null(x) || is.na(x),
                           logical(1))]
      if(!is.null(held$weight)) rec$weight <- held$weight
      if(!is.null(held$direction))
        rec$direction <- c(from = "tail", to = "head")[[held$direction]]
      held <- held[setdiff(names(held), c("weight", "direction"))]
      if(length(held)) rec$attrs <- held
      rec
    })
  }), recursive = FALSE) %||% list()
  out$nodes <- lapply(seq_len(n), function(i)
    record(nodes %||% dplyr::tibble(.rows = n), i, node_ids[i], "node"))
  out$edges <- lapply(seq_len(nrow(ties)), function(i)
    record(ties, i, edge_ids[i], "edge"))
  writeLines(enc2utf8(jsonlite::toJSON(out, auto_unbox = TRUE, digits = NA,
                                       pretty = TRUE)),
             filename, useBytes = TRUE)
}

# The values in one row of a table as a named list for writing, less those
# that are missing. A date is written as text, as JSON has no dates.
.hif_values <- function(row) {
  out <- lapply(row, function(x) {
    x <- if(is.list(x)) x[[1]] else x
    if(inherits(x, c("Date", "POSIXt", "factor", "mdate"))) as.character(x) else
      as.vector(x)
  })
  out[!vapply(out, function(x) length(x) == 0 || all(is.na(x)), logical(1))]
}

# nocov end
# Graph attributes in GraphML and GML ####

# GraphML and GML hold one value for each graph attribute, and igraph's
# writers keep only the first of several. A network's metadata often holds
# several, such as the names of its modes or the direction of each layer,
# so such a value is written as one string, which `.decode_graph_attrs()`
# reads back: "snet:<type>:" and then the values, each percent-encoded and
# separated by ";", with any name before an "=".
.encode_graph_attrs <- function(g, format) {
  # A table, such as the changes or the missing ties of a network, has no
  # place in either format, so it is left out, and the user is told.
  tables <- Filter(function(a) !is.atomic(igraph::graph_attr(g, a)),
                   igraph::graph_attr_names(g))
  if (length(tables)) {
    snet_warn("{format} holds no tables, so {.val {tables}} {?is/are} not written.")
    for (a in tables) g <- igraph::delete_graph_attr(g, a)
  }
  for (a in igraph::graph_attr_names(g)) {
    v <- igraph::graph_attr(g, a)
    if (!is.atomic(v) || length(v) == 0) next
    if (length(v) == 1 && is.null(names(v))) next
    type <- class(v)[1]
    if (!type %in% c("character", "logical", "integer", "numeric")) next
    g <- igraph::set_graph_attr(g, a, .encode_value(v))
  }
  g
}

# Encodes one value as "snet:<type>:" and its elements, each percent-encoded,
# separated by ";", and with any name before an "=".
.encode_value <- function(v) {
  vals <- .pct_encode(v)
  if (!is.null(names(v))) vals <- paste0(.pct_encode(names(v)), "=", vals)
  paste0("snet:", class(v)[1], ":", paste(vals, collapse = ";"))
}

# Decodes a value that `.encode_value()` encoded, and returns any other as it is.
.decode_value <- function(v) {
  if (!is.character(v) || length(v) != 1 || is.na(v) || !startsWith(v, "snet:"))
    return(v)
  parts <- regmatches(v, regexec("^snet:([a-z]+):(.*)$", v))[[1]]
  if (length(parts) != 3) return(v)
  items <- if (nzchar(parts[3])) strsplit(parts[3], ";", fixed = TRUE)[[1]] else
    character(0)
  named <- length(items) > 0 && all(grepl("=", items, fixed = TRUE))
  vals <- .pct_decode(if (named) sub("^[^=]*=", "", items) else items)
  vals <- switch(parts[2],
                 logical = as.logical(vals),
                 integer = as.integer(vals),
                 numeric = as.numeric(vals),
                 vals)
  if (named) names(vals) <- .pct_decode(sub("=.*$", "", items))
  vals
}

# A list of names is encoded even where it holds only one, so that it is read
# back as a vector of names rather than as one value.
.encode_one <- function(x) paste0("snet:character:", paste(.pct_encode(x), collapse = ";"))

.decode_graph_attrs <- function(g) {
  for (a in igraph::graph_attr_names(g)) {
    v <- igraph::graph_attr(g, a)
    if (!is.character(v) || length(v) != 1 || is.na(v) ||
        !startsWith(v, "snet:")) next
    g <- igraph::set_graph_attr(g, a, .decode_value(v))
  }
  # `write_gml()` keeps the direction of each layer under another name,
  # since GML reserves 'directed' for the network as a whole and drops the
  # underscores from the names of attributes.
  if ("snetdirected" %in% igraph::graph_attr_names(g)) {
    g <- igraph::set_graph_attr(g, "directed",
                                igraph::graph_attr(g, "snetdirected"))
    g <- igraph::delete_graph_attr(g, "snetdirected")
  }
  g
}

# Every character but a letter or digit is written as "%" and its hex code,
# so that no value can be mistaken for a separator, and a missing value is
# written as ".NA.", which no encoded value can be.
.pct_encode <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s)) return(".NA.")
    chars <- strsplit(enc2utf8(s), "")[[1]]
    keep <- grepl("^[A-Za-z0-9]$", chars)
    chars[!keep] <- vapply(chars[!keep], function(ch)
      paste0("%", toupper(as.character(charToRaw(ch))), collapse = ""), "")
    paste(chars, collapse = "")
  }, "", USE.NAMES = FALSE)
}

.pct_decode <- function(x) {
  vapply(x, function(s) {
    if (identical(s, ".NA.")) return(NA_character_)
    out <- utils::URLdecode(s)
    Encoding(out) <- "UTF-8"
    out
  }, "", USE.NAMES = FALSE)
}

# Pajek ####

# Whether a Pajek file holds one network as lists, with no matrices,
# partitions, or vectors, which `.pajek_read_simple()` reads.
.pajek_is_simple <- function(lines) {
  stars <- tolower(sub("^\\s*\\*(\\S+).*$", "\\1",
                       grep("^\\s*\\*", lines, value = TRUE)))
  all(stars %in% c("network", "vertices", "arcs", "edges")) &&
    sum(stars == "vertices") == 1 && sum(stars == "network") <= 1
}

.pajek_read_simple <- function(lines) {
  info <- .pajek_info_read(lines)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "%")]
  star <- startsWith(lines, "*")
  section <- cumsum(star)
  heads <- tolower(sub("^\\*(\\S+).*$", "\\1", lines))
  rest <- function(i) trimws(sub("^\\*\\S+", "", lines[i]))
  # The vertices: their number, the number in the first mode where there are
  # two, and a label for each vertex where the file gives one.
  vl <- which(star & heads == "vertices")
  dims <- suppressWarnings(as.integer(strsplit(rest(vl), "\\s+")[[1]]))
  n <- dims[1]
  n1 <- if (length(dims) > 1 && !is.na(dims[2])) dims[2] else NA
  labels <- rep(NA_character_, n)
  for (r in lines[section == section[vl] & !star]) {
    tok <- scan(text = r, what = "character", quiet = TRUE)
    if (length(tok) > 1) labels[as.integer(tok[1])] <- tok[2]
  }
  # The ties, in sections of arcs (directed) or edges (undirected).
  # A section headed, say, `*Arcs :1 "advice"` holds one relation.
  ties <- lapply(which(star & heads %in% c("arcs", "edges")), function(s) {
    rows <- lines[section == section[s] & !star]
    if (!length(rows)) return(NULL)
    tok <- lapply(rows, function(r) scan(text = r, what = "character",
                                          quiet = TRUE))
    rel <- regmatches(rest(s), regexec('"([^"]*)"', rest(s)))[[1]]
    data.frame(from = as.integer(vapply(tok, `[`, "", 1)),
               to = as.integer(vapply(tok, `[`, "", 2)),
               weight = suppressWarnings(as.numeric(
                 vapply(tok, function(x) if (length(x) > 2) x[3] else "1", ""))),
               layer = if (length(rel) > 1) rel[2] else NA_character_,
               arc = heads[s] == "arcs")
  })
  ties <- do.call(rbind, ties)
  if (is.null(ties))
    ties <- data.frame(from = integer(0), to = integer(0), weight = numeric(0),
                       layer = character(0), arc = logical(0))
  # The section headers give the direction, even of a section with no ties.
  directed <- any(heads[star] == "arcs")
  # Where the relations are named, the direction of each is recorded,
  # as a 'stocnet' records the direction of each layer.
  layer_dir <- if (any(!is.na(ties$layer)))
    tapply(ties$arc, ties$layer, any)[unique(stats::na.omit(ties$layer))] else NULL
  # In a network with both, an edge is an arc each way.
  if (directed && any(!ties$arc)) {
    back <- ties[!ties$arc, ]
    back[c("from", "to")] <- back[c("to", "from")]
    ties <- rbind(ties, back)
  }
  ties$arc <- NULL
  if (all(is.na(ties$weight) | ties$weight == 1)) ties$weight <- NULL
  if (all(is.na(ties$layer))) ties$layer <- NULL
  vertices <- data.frame(name = as.character(seq_len(n)))
  if (!is.na(n1)) vertices$type <- seq_len(n) > n1
  ties$from <- as.character(ties$from)
  ties$to <- as.character(ties$to)
  g <- igraph::graph_from_data_frame(ties, directed = directed,
                                     vertices = vertices)
  if (any(!is.na(labels))) {
    labels[is.na(labels)] <- as.character(which(is.na(labels)))
    igraph::V(g)$name <- labels
  } else g <- igraph::delete_vertex_attr(g, "name")
  nl <- which(star & heads == "network")
  if (length(nl) && nzchar(rest(nl)))
    g <- igraph::set_graph_attr(g, "name", rest(nl))
  if (!is.null(layer_dir))
    g <- igraph::set_graph_attr(g, "directed",
                                stats::setNames(as.logical(layer_dir),
                                                names(layer_dir)))
  # The direction is read from the ties, which the comments do not override.
  for (k in setdiff(names(info), "directed"))
    g <- igraph::set_graph_attr(g, k, info[[k]])
  as_stocnet(g)
}

# The information of any network, read as a 'stocnet' records it.
.info_of <- function(.data) {
  if (inherits(.data, "stocnet")) .data$info else as_stocnet(.data)$info
}

# The '*Network' line names the network, and a comment line
# '% snet <key> <value>' holds each other element of its information,
# encoded as `.encode_graph_attrs()` encodes them.
.pajek_info_lines <- function(info) {
  info <- info[vapply(info, function(v) is.atomic(v) && length(v) > 0, logical(1))]
  info <- info[setdiff(names(info), "directed")]
  head <- if (is.character(info$name) && length(info$name) == 1)
    paste("*Network", info$name) else character(0)
  rest <- info[setdiff(names(info), "name")]
  c(head, vapply(names(rest), function(k)
    paste("% snet", k, .encode_value(rest[[k]])), ""))
}

.pajek_info_read <- function(lines) {
  info <- list()
  for (l in grep("^\\s*% snet \\S+ ", lines, value = TRUE)) {
    parts <- strsplit(trimws(sub("^\\s*% snet ", "", l)), " ", fixed = TRUE)[[1]]
    info[[parts[1]]] <- .decode_value(paste(parts[-1], collapse = " "))
  }
  info
}


# Writes each layer of a network as a relation of its own, in a section
# headed `*Arcs :k "layer"` where the layer is directed or `*Edges` where not.
.pajek_write_layers <- function(.data, filename) {
  x <- as_stocnet(.data)
  n <- net_nodes(x)
  head <- paste("*Vertices", n)
  if (is_twomode(x)) {
    second <- as.logical(node_is_mode(x))
    # Pajek counts the first mode first, so the nodes are put in that order.
    if (is.unsorted(second)) {
      x <- arrange_nodes(x, !!second)
      second <- sort(second)
    }
    head <- paste(head, sum(!second))
  }
  vlines <- if (is_labelled(x))
    sprintf('%d "%s"', seq_len(n), gsub('"', "'", node_names(x))) else
      character(0)
  ties <- x$ties
  layers <- unique(ties$layer)
  directed <- x$info$directed
  out <- c(head, vlines)
  for (k in seq_along(layers)) {
    lt <- ties[ties$layer == layers[k], ]
    dir <- if (!is.null(names(directed)) && layers[k] %in% names(directed))
      directed[[layers[k]]] else isTRUE(directed[1])
    w <- if ("weight" %in% names(lt)) paste0(" ", lt$weight) else ""
    out <- c(out, sprintf('*%s :%d "%s"', if (dir) "Arcs" else "Edges", k,
                          layers[k]),
             paste0(lt$from, " ", lt$to, w))
  }
  writeLines(out, filename)
  filename
}

# DyNetML ####

# Writes each element of a network's information as a property, with its
# type, encoding any that holds several values as `.encode_value()` does.
.dynetml_write_properties <- function(parent, info) {
  info <- info[vapply(info, function(v) is.atomic(v) && length(v) > 0, logical(1))]
  if (!length(info)) return(invisible(parent))
  props <- xml2::xml_add_child(parent, "properties")
  for (k in names(info)) {
    v <- info[[k]]
    simple <- length(v) == 1 && is.null(names(v))
    type <- if (!simple) "snet" else
      switch(class(v)[1], numeric = "double", integer = "integer",
             logical = "boolean", "string")
    xml2::xml_add_child(props, "property", name = k, type = type,
                        value = if (simple) as.character(v) else .encode_value(v))
  }
  invisible(parent)
}

.dynetml_value <- function(value, type) {
  if (is.na(value)) return(NA)
  switch(if (is.na(type)) "string" else type,
         snet = .decode_value(value),
         double = as.numeric(value),
         integer = as.integer(value),
         boolean = as.logical(value),
         value)
}
