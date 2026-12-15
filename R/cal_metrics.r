#'@title Calculate the Metrics

#'@description
#' The aim is to calculate the metrics in output.yaml and export as list file 

#' @name cal_metrics
#' @param metric_yaml_file Character: Name of the YAML file containing the list of metrics.
#' @param model_filter character: name of the model to be extracted (GLM, SELMAPROTBAS, WET). If all model outputs, it should be set to model= "all"
#' @param wq_config_file character: path to the LakeEnsemblR_WQ config file (e.g. "LakeEnsemblR_WQ.yaml"), used to expand phytoplankton/zooplankton group templates in the metrics dictionary.
#' @param layers character: \code{"profile"} (default) keeps the depth profiles
#'   (\code{Depth_<z>} columns). \code{"epi_hypo"} reduces every depth profile to
#'   daily means of the epilimnion and hypolimnion (columns \code{epi} and
#'   \code{hypo}), split at the daily thermocline of the model's
#'   \code{Temp_degreeCelcius} profile (\code{rLakeAnalyzer::thermo.depth()});
#'   when the lake is mixed both hold the whole-column mean. The means are
#'   weighted by the water volume each output depth represents (from the
#'   bathymetry file in \code{metric_yaml_file}). Needs
#'   \code{Temp_degreeCelcius} in the metrics file. Metrics without depth columns
#'   are kept as they are.
#'
#' @return A list of extractedf variables for each model and for each metric defined in output.yaml
#'
#' @examplesIf requireNamespace("GLMr", quietly = TRUE) && requireNamespace("WETr", quietly = TRUE) && requireNamespace("SelmaprotbasR", quietly = TRUE) && requireNamespace("SimstratR", quietly = TRUE)
#' \donttest{
#' ex <- lerwq_example()
#' library(LakeEnsemblR)  # export_config() needs LakeEnsemblR attached
#' export_config("LakeEnsemblR.yaml", folder = ex,
#'               model = c("GLM", "GOTM", "Simstrat"))
#' export_config_wq("LakeEnsemblR_WQ.yaml", folder = ex)
#' run_ensemble_wq("LakeEnsemblR_WQ.yaml", models = "GLM-AED", folder = ex,
#'                 verbose = FALSE)
#'
#' # Harmonized metrics listed in Output.yaml, for GLM-AED
#' old <- setwd(ex)
#' metrics <- cal_metrics(metric_yaml_file = "Output.yaml", model_filter = "GLM",
#'                        wq_config_file = "LakeEnsemblR_WQ.yaml")
#' names(metrics)
#' head(metrics$DO_gramsPerCubicMeter$GLM[[1]][, 1:5])
#' setwd(old)
#' }
#' 
#' @importFrom utils read.csv 
#' @importFrom ncdf4 nc_open nc_close
#' @importFrom rLakeAnalyzer load.bathy
#' @import dplyr

#' @export
#' 
#' 


cal_metrics <- function(metric_yaml_file, model_filter = "all", wq_config_file,
                        layers = c("profile", "epi_hypo")) {
layers <- match.arg(layers)
if (!identical(model_filter, "all") && !is.character(model_filter)) {
    stop("model_filter must be either 'all' or a character vector of model names.")
  }
    # Only require the model(s) actually being extracted to have an existing
    # output folder -- a config listing multiple coupled models (e.g. a
    # shared Output.yaml) should not fail here just because a model outside
    # model_filter was never run in this particular setup.
    cfg <- load_config(metric_yaml_file, required_models = model_filter)

    bathy_file <- cfg$bathy_file
    config_file <- cfg$LER_config_file
    dict_file <- cfg$metrics_dict_file

    metric_out <- list()
    
  #  bathy_file <- file.path(folder, bathy_file)

    # Extract the information from metric dictionary regarding output.yaml

    sel_metric <- check_the_metrics(metric_yaml_file, dict_file)


sel_metric <- expand_templates(sel_metric, wq_config_file)

# remove duplicates
sel_metric <- sel_metric %>%
  distinct(metric_name, model, variable_model_name, .keep_all = TRUE)

# Create metric_instance keys for output.
# Prefer clean metric names and only append variable_model_name when needed
# to keep keys unique within a model.
sel_metric$metric_instance <- sel_metric$metric_name
dupl_metric_model <- duplicated(sel_metric[, c("metric_name", "model")]) |
  duplicated(sel_metric[, c("metric_name", "model")], fromLast = TRUE)
sel_metric$metric_instance[dupl_metric_model] <- paste(
  sel_metric$metric_name[dupl_metric_model],
  sel_metric$variable_model_name[dupl_metric_model],
  sep = "_"
)

sel_metric$metric_mod <- paste(
  sel_metric$metric_instance,
  sel_metric$model,
  sep = "_"
)
#     sel_metric <- check_the_metrics(metric_yaml_file, dict_file)
    
# # dynamic phyto zoop

#  sel_metric <- sel_metric %>%
#   dplyr::distinct(
#     metric_name,
#     model,
#     variable_model_name,
#     .keep_all = TRUE
#   )
#  sel_metric$metric_instance <- paste(
#   sel_metric$metric_name,
#   sel_metric$variable_model_name,
#   sep = "_"
# )
# sel_metric$metric_mod <- paste(sel_metric$metric_instance, sel_metric$model, sep = "_")

# Force model_filter to be a vector unless it's "all"
if (!identical(model_filter, "all")) {
  if (!is.character(model_filter)) {
    model_filter <- as.character(model_filter)
  }

  sel_metric <- sel_metric %>% dplyr::filter(model %in% model_filter)

  # Optional: check if anything is left
  if (nrow(sel_metric) == 0) {
    stop("No metrics found for the selected model(s): ", paste(model_filter, collapse = ", "))
  }
}

    # Accept both standard CSV bathymetry and Lake Analyzer .bth formats.
    bathy_file <- load_bathy_depth_area(bathy_file)

    # Extract all the variables and harmonize the units
    ext_data <- extract_variable_list(sel_metric, metric_yaml_file, model_filter = model_filter)
   # selected_keys <- paste(sel_metric$metric_name, sel_metric$model, sep = "_")
   selected_keys <- paste(sel_metric$metric_instance, sel_metric$model, sep = "_")

    # Check if both blue_ice_thickness and white_ice_thickness exist in ext_data
    # (before the selected_keys filter below, which would drop them)
        if ("Ice_Thickness_meter_GLM_blue_ice_thickness" %in% names(ext_data) & 
            "Ice_Thickness_meter_GLM_white_ice_thickness" %in% names(ext_data)) {


        # Extract the blue ice and white ice data frames
        blue_ice <- ext_data$Ice_Thickness_meter_GLM_blue_ice_thickness[[1]]
        white_ice <- ext_data$Ice_Thickness_meter_GLM_white_ice_thickness[[1]]
  

  # Combine blue_ice_thickness and white_ice_thickness
        combined_ice <- blue_ice
        combined_ice$ice_thickness <- blue_ice$blue_ice_thickness + white_ice$white_ice_thickness
        combined_ice <- combined_ice[,-2]  # Remove blue_ice_thickness column

        ext_data[["Ice_Thickness_meter_GLM"]] <- list(Hice_combined = combined_ice)
    
        # Remove the blue and white ice entries from ext_data
        ext_data$Ice_Thickness_meter_GLM_blue_ice_thickness <- NULL
        ext_data$Ice_Thickness_meter_GLM_white_ice_thickness <- NULL

}
    ext_data <- ext_data[names(ext_data) %in% selected_keys]

# Merge Metric name with lake model to match the extracted dataframe
   # sel_metric$metric_mod <- paste(sel_metric$metric_name, sel_metric$model, sep= "_") 

    sel_metric$metric_mod <- paste(sel_metric$metric_instance, sel_metric$model, sep= "_")

    var_list <- names(ext_data)

    for (i in 1:length(var_list)) {
        print(var_list[i])

       # Use metric_name and model from sel_metric directly
        sel_metric_sub <- sel_metric %>%
                          filter(metric_mod == var_list[i])
        
        if (nrow(sel_metric_sub) != 1) {
  stop(
    "metric_mod not unique: ", var_list[i],
    " -> rows found: ", nrow(sel_metric_sub)
  )
}

metric_name <- sel_metric_sub$metric_name[1]
model_name  <- sel_metric_sub$model[1]

        # Initialize the metric list if it doesn't exist
        if (!metric_name %in% names(metric_out)) {
            metric_out[[metric_name]] <- list()
        }

        var_x <- ext_data[[var_list[i]]][1]
        var_x_sub <- names(var_x)
        var_x_df <- var_x[[var_x_sub]]
  


        # Check if function_name is empty
        if (sel_metric_sub$function_name == "") {
           # metric_out[[metric_name]][[model_name]] <- var_x_df
           metric_instance <- sel_metric_sub$metric_instance

if (!model_name %in% names(metric_out[[metric_name]])) {
  metric_out[[metric_name]][[model_name]] <- list()
}

metric_out[[metric_name]][[model_name]][[metric_instance]] <- var_x_df
        } else {
            # Extract the metric function
            met_fun <- get(sel_metric_sub$function_name)
            
            # Extract arguments needed for functions 
            args_list <- sel_metric_sub$arguments[[1]]

            # Handle NULL or empty args_list
            if (is.null(args_list)) {
                args_list <- list()
            }
            
            # Special handling for 'cal_anoxic_date' function
            if (sel_metric_sub$function_name == "cal_anoxic_date") {
                metric_i <- do.call(met_fun, c(list(var_x_df, bathy_file), args_list))
            } else {
                metric_i <- do.call(met_fun, c(list(var_x_df), args_list))    
            }
            
            # Store the calculated metric in the output list
           # metric_out[[metric_name]][[model_name]] <- metric_i
           metric_instance <- sel_metric_sub$metric_instance

if (!model_name %in% names(metric_out[[metric_name]])) {
  metric_out[[metric_name]][[model_name]] <- list()
}

metric_out[[metric_name]][[model_name]][[metric_instance]] <- metric_i
        }



          
    }

if ("DIC_gramsPerCubicMeter" %in% names(metric_out) & 
            "DOC_gramsPerCubicMeter" %in% names(metric_out)) {

  .extract_metric_df <- function(x) {
    if (is.data.frame(x)) {
      return(x)
    }
    if (is.list(x) && length(x) > 0) {
      # metrics are stored by metric_instance; use the first available instance
      if (is.data.frame(x[[1]])) {
        return(x[[1]])
      }
    }
    NULL
  }
  
  DIC_mod_names <- names(metric_out[["DIC_gramsPerCubicMeter"]])
  DOC_mod_names <- names(metric_out[["DOC_gramsPerCubicMeter"]])
  
  for ( model in DIC_mod_names){
    
    DIC <- .extract_metric_df(metric_out[["DIC_gramsPerCubicMeter"]][[model]])
    DOC <- .extract_metric_df(metric_out[["DOC_gramsPerCubicMeter"]][[model]])

    if (is.null(DIC) || is.null(DOC)) {
      next
    }
    
    # Check if Date columns are the same in both dataframes (for safety)
    if (!all(DIC$datetime == DOC$datetime)) {
      stop("Date columns in DIC_gramsPerCubicMeter and DOC_gramsPerCubicMeter do not match!")
    }
    # divide the corresponding columns directly (excluding datetime column)
    DIC_DOC_ratio <- data.frame(datetime = DIC$datetime, .safe_ratio(DIC[, -1], DOC[, -1]))
    
    # Initialize the ratio list if it doesn't exist
            if (!"DIC_DOC_ratio" %in% names(metric_out)) {
                metric_out[["DIC_DOC_ratio"]] <- list()
            }

            # Store the ratio in the output list
            metric_out[["DIC_DOC_ratio"]][[model]] <- DIC_DOC_ratio
    
  }
  
}



if ("Nitrif_gramsPerCubicMeterPerDay" %in% names(metric_out) & 
            "DO_gramsPerCubicMeter" %in% names(metric_out) &
            "Temp_degreeCelcius" %in% names(metric_out) &
            "NH4_gramsPerCubicMeter" %in% names(metric_out)) {
  

NH4_raw <- metric_out[["NH4_gramsPerCubicMeter"]][["SELMAPROTBAS"]]
DO_raw  <- metric_out[["DO_gramsPerCubicMeter"]][["SELMAPROTBAS"]]
WT_raw  <- metric_out[["Temp_degreeCelcius"]][["SELMAPROTBAS"]]

if (is.list(NH4_raw) && length(NH4_raw) > 0) NH4_raw <- NH4_raw[[1]]
if (is.list(DO_raw)  && length(DO_raw) > 0)  DO_raw  <- DO_raw[[1]]
if (is.list(WT_raw)  && length(WT_raw) > 0)  WT_raw  <- WT_raw[[1]]

if (is.data.frame(NH4_raw) && is.data.frame(DO_raw) && is.data.frame(WT_raw)) {

NH4_selma <- NH4_raw %>%
  mutate(across(-datetime, ~ . * 1000/14)) # mmol/m3

DO_selma <- DO_raw %>%
  mutate(across(-datetime, ~ . * 1000/32)) # mmol/m3

WT_selma <- WT_raw


nitri_selma <- cal_nitrif_selma(DO_selma, WT_selma, NH4_selma)

metric_out[["Nitrif_gramsPerCubicMeterPerDay"]][["SELMAPROTBAS"]] = nitri_selma

}

}
  


if ("TP_gramsPerCubicMeter" %in% names(metric_out) & 
            "Total_Chla_miligramsPerCubicMeter" %in% names(metric_out)) {
  
  TP_mod_names <- names(metric_out[["TP_gramsPerCubicMeter"]])
  TChla_mod_names <- names(metric_out[["Total_Chla_miligramsPerCubicMeter"]])
  
  for ( model in TP_mod_names){
    
    TP<- metric_out[["TP_gramsPerCubicMeter"]][[model]][[1]]
    TChla<- metric_out[["Total_Chla_miligramsPerCubicMeter"]][[model]][[1]]
    
    # Debugging prints
            print(paste("Processing TP and Chla for model:", model))
            print(paste("TP extracted:", !is.null(TP)))
            print(paste("TChla extracted:", !is.null(TChla)))
    # Check if Date columns are the same in both dataframes (for safety)
    if (!all(TP$datetime == TChla$datetime)) {
      stop("Date columns in TP_gramsPerCubicMeter and Total_Chla_miligramsPerCubicMeter do not match!")
    }
    # Unit of Tchla was g/L, hence it is divided by 1000 to harmonize the units
    Chla_TP_ratio <- data.frame(datetime = TChla$datetime, .safe_ratio(TChla[, -1]/1000, TP[, -1]))
    
    # Initialize the ratio list if it doesn't exist
            if (!"Chla_TP_ratio" %in% names(metric_out)) {
                metric_out[["Chla_TP_ratio"]] <- list()
            }

            # Store the ratio in the output list
            metric_out[["Chla_TP_ratio"]][[model]] <- Chla_TP_ratio
    
  }
  
}

if ("TP_gramsPerCubicMeter" %in% names(metric_out) & 
            "TN_gramsPerCubicMeter" %in% names(metric_out)) {
  
  TP_mod_names <- names(metric_out[["TP_gramsPerCubicMeter"]])
  TN_mod_names <- names(metric_out[["TN_gramsPerCubicMeter"]])
  
  for ( model in TP_mod_names){
    
    TP<- metric_out[["TP_gramsPerCubicMeter"]][[model]][[1]]
    TN<- metric_out[["TN_gramsPerCubicMeter"]][[model]][[1]]
    
    # Debugging prints
            print(paste("Processing TP and TN for model:", model))
            print(paste("TP extracted:", !is.null(TP)))
            print(paste("TN extracted:", !is.null(TN)))
    # Check if Date columns are the same in both dataframes (for safety)
    if (!all(TP$datetime == TN$datetime)) {
      stop("Date columns in TP_gramsPerCubicMeter and TN_gramsPerCubicMeter do not match!")
    }
    
   TN_TP_ratio <- data.frame(datetime = TN$datetime, .safe_ratio(TN[, -1], TP[, -1]))
    
    # Initialize the ratio list if it doesn't exist
            if (!"TN_TP_ratio" %in% names(metric_out)) {
                metric_out[["TN_TP_ratio"]] <- list()
            }

            # Store the ratio in the output list
            metric_out[["TN_TP_ratio"]][[model]] <- TN_TP_ratio


  }

}

    # epi/hypo means weighted by the volume each output depth represents
    if (layers == "epi_hypo") metric_out <- .metrics_epi_hypo(metric_out, bathy = bathy_file)

    return(metric_out)
}