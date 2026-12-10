#' Create a spacemodel object
#'
#' @description
#' Constructor for the `spacemodel` class. This function combines spatial data
#' (a raster stack) and ecological data (a trophic table) into a single object
#' used for modelling.
#'
#' @param raster_stack A \code{\link[terra]{SpatRaster}} object (multi-layer stack) representing
#' the spatial distribution of the species or groups.
#' @param trophic_tbl An object of class \code{trophic_tbl} containing the
#' ecological parameters and properties of the species.
#'
#' @details
#' The function performs several checks to ensure data consistency:
#' \itemize{
#'   \item Verifies that \code{raster_stack} is a \code{SpatRaster}.
#'   \item Verifies that \code{trophic_tbl} is a \code{trophic_tbl} object.
#'   \item Ensures the number of raster layers matches the number of levels in the trophic table.
#'   \item Ensures that the names of the raster layers match the names in the trophic table.
#' }
#'
#' @return An object of class \code{spacemodel}: a \code{\link[terra]{SpatRaster}}
#' (every terra function works on it) with the following additional attributes:
#' \itemize{
#'   \item \code{trophic_tbl}: The \code{trophic_tbl} object passed as input.
#'   \item \code{spacemodel}: A logical flag set to \code{TRUE}, kept for
#'   compatibility with code written for earlier versions.
#' }
#' Printing it shows the layers with their trophic level, then the raster.
#' \code{plot(x, graph = TRUE)} draws the food web; \code{plot(x)} and
#' \code{plot(x, y)} plot the layers as for any \code{SpatRaster}.
#'
#' @seealso \code{\link[terra]{rast}}, \code{trophic_tbl}
#'
#' @examples
#' library(terra)
#' r <- rast(nrows = 10, ncols = 10, nlyrs = 2, vals = runif(200))
#' names(r) <- c("soil", "plant")
#' web <- trophic() |> add_link("soil", "plant", 1)
#' model <- spacemodel(r, web)
#' model
#' plot(model, graph = TRUE)
#'
#' @export
spacemodel <- function(raster_stack, trophic_tbl) {
  if (!inherits(raster_stack, "SpatRaster")) {
    stop("raster_stack must be a SpatRaster object")
  }
  if (!inherits(trophic_tbl, "trophic_tbl")) {
    stop("trophic_tbl must be an trophic_tbl object")
  }
  levels <- attr(trophic_tbl, "level")
  if(dim(raster_stack)[[3]] != length(levels)){
    stop("raster_stack and trophic_tbl must have the same length")
  }
  if (anyDuplicated(names(raster_stack)) ||
      !setequal(names(raster_stack), names(levels))) {
    stop("elements in raster_stack and trophic_tbl must have the same names")
  }

  # the stack, as an object of class spacemodel (a SpatRaster)
  model <- methods::new("spacemodel", raster_stack)
  attr(model, "trophic_tbl") <- trophic_tbl
  attr(model, "spacemodel") <- TRUE

  return(model)
}

#' @rdname spacemodel
#' @exportClass spacemodel
#' @importClassesFrom terra SpatRaster
methods::setClass("spacemodel", contains = "SpatRaster")

# ===============================
# Raster Constructor
# ===============================
#' Create a RasterStack from a list of rasters and names
#'
#' @description
#' This function creates a `SpatRaster` stack from a list of rasters and assigns unique names to each layer.
#'
#' @param raster_list A list of `SpatRaster` objects or file paths to raster files.
#' @param names A character vector of unique names for each raster layer in the stack.
#'
#' @return A \code{\link[terra]{SpatRaster}} object with named layers.
#'
#' @details
#' The function checks that the length of `raster_list` matches the length of `names`,
#' and that all names are unique. If not, it stops with an error.
#'
#' @examples
#' # Example with terra rasters
#' library(terra)
#' r1 <- rast(nrows=10, ncols=10, vals=1:100)
#' r2 <- rast(nrows=10, ncols=10, vals=101:200)
#' raster_stack(list(r1, r2), c("layer1", "layer2"))
#'
#' @export
#' @importFrom terra rast
raster_stack <- function(raster_list, names=NULL) {
  if(is.null(names)){
    names <- names(raster_list)
  }
  if (length(raster_list) != length(names)) {
    stop("'raster_list' and 'names' should have the same length")
  }
  if (length(unique(names)) != length(names)) {
    stop("'names' have to be unique")
  }
  stack <- terra::rast(raster_list)
  names(stack) <- names
  return(stack)
}

# ===============================
# Adidtional Function for Exploring
# ===============================

#' @rdname spacemodel
#' @param object A \code{spacemodel}.
#' @exportMethod show
methods::setMethod("show", "spacemodel", function(object) {
  levels <- attr(attr(object, "trophic_tbl"), "level")
  cat("spacemodel:", terra::nlyr(object), "layers, trophic level in brackets\n")
  lay <- names(object)
  cat(strwrap(paste0(lay, " (", levels[lay], ")", collapse = ", "), prefix = "  "), sep = "\n")
  cat("\n")
  methods::callNextMethod()
})

#' @rdname spacemodel
#' @param x A \code{spacemodel}.
#' @param y Missing: all layers are plotted, as for a \code{SpatRaster}.
#' @param graph Logical. \code{TRUE} to draw the food web instead of the layers.
#' @param ... Passed to \code{plot()} of the food web or of the raster.
#' @exportMethod plot
#' @importMethodsFrom terra plot
methods::setMethod("plot", methods::signature(x = "spacemodel", y = "missing"),
  function(x, y, graph = FALSE, ...) {
    if (graph) return(invisible(plot(attr(x, "trophic_tbl"), ...)))
    terra::plot(methods::as(x, "SpatRaster"), ...)
  })
