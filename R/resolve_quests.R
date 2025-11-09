#' resolve_quests
#'
#' @description
#' Not meant to be called by the player.
#' 
#' @noRd
resolve_quests <- function() {
  # get current coords
  curr_loc <- dplyr::filter(game_state$world, Current_loc)
  
  # Call each quest-specific resolver
  resolve_missing_daughter(curr_loc)
  # Future quests:
  # resolve_lost_relic(curr_loc)
  # resolve_bandit_raid(curr_loc)
}
