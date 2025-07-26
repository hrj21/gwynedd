#' quests
#'
#' @description
#' Display's the player's active and completed quests.
#'
#' @export
#'
quests <- function() {
  visible_quests <- game_state$quests |> 
    dplyr::filter(Status %in% c("Active", "Complete")) |> 
    dplyr::select(Name, Description, Status) |> 
    dplyr::arrange(Status)
  
  print(knitr::kable(visible_quests))
}
