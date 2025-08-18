defmodule Tarabish.CardGame do
  @moduledoc """
  Main module to handle the card game logic.
  This module provides a unified interface to all card game functionality.
  """

  alias Tarabish.CardGame.{
    GameState,
    PlayerManagement,
    CardManagement,
    GameFlow,
    Bidding,
    TrickTaking,
    Scoring
  }

  # Re-export the GameState struct and types
  defstruct [
    :phase,
    :seats,
    :deck,
    :hands,
    :observers,
    :trump_suit,
    :dealer,
    :current_bidder,
    :declarer,
    :current_player,
    :trick,
    :tricks_won,
    :team_scores,
    :winner,
    :hand_scores,
    :trick_number,
    :runs,
    :run_shown
  ]

  @type seat :: :north | :south | :east | :west

  @type t :: %__MODULE__{
          phase: :waiting | :dealt | :bidding | :dealing_remaining | :playing | :game_over,
          seats: map(),
          deck: list(Tarabish.Card.t()),
          hands: map(),
          observers: map(),
          trump_suit: Tarabish.Card.suit() | nil,
          dealer: seat() | nil,
          current_bidder: seat() | nil,
          declarer: seat() | nil,
          current_player: seat() | nil,
          trick: list({seat(), Tarabish.Card.t()}) | nil,
          tricks_won: map(),
          team_scores: %{team1: integer(), team2: integer()},
          winner: :team1 | :team2 | nil,
          hand_scores: %{team1: integer(), team2: integer()},
          trick_number: integer(),
          runs: map() | nil,
          run_shown: boolean()
        }

  # GameState functions
  defdelegate init_game(), to: GameState

  # PlayerManagement functions
  defdelegate available_seats(game_state), to: PlayerManagement
  defdelegate seat_available?(game_state, seat), to: PlayerManagement
  defdelegate add_player_to_seat(game_state, player_id, player_name, seat), to: PlayerManagement
  defdelegate remove_player(game_state, player_id), to: PlayerManagement
  defdelegate toggle_player_ready(game_state, player_id), to: PlayerManagement
  defdelegate players(game_state), to: PlayerManagement
  defdelegate all_players_ready?(game_state), to: PlayerManagement
  defdelegate add_observer(game_state, observer_id, observer_name), to: PlayerManagement
  defdelegate remove_observer(game_state, observer_id), to: PlayerManagement
  defdelegate observers(game_state), to: PlayerManagement
  defdelegate total_people(game_state), to: PlayerManagement

  # CardManagement functions
  defdelegate create_deck(), to: CardManagement

  # GameFlow functions
  defdelegate deal_cards(game_state), to: GameFlow
  defdelegate reset_to_waiting(game_state), to: GameFlow
  defdelegate deal_remaining(game_state), to: GameFlow
  defdelegate players_in_order(game_state), to: GameFlow
  defdelegate next_seat(seat), to: GameFlow
  defdelegate previous_seat(seat), to: GameFlow

  # Bidding functions
  defdelegate make_bid(game_state, seat, suit), to: Bidding
  defdelegate pass_bid(game_state, seat), to: Bidding
  defdelegate is_players_bid_turn?(game_state, seat), to: Bidding

  # TrickTaking functions
  defdelegate play_card(game_state, seat, card), to: TrickTaking
  defdelegate is_legal_play?(game_state, seat, card), to: TrickTaking
  defdelegate get_player_id(game_state, seat), to: TrickTaking
  defdelegate determine_trick_winner(game_state, trick), to: TrickTaking

  # Scoring functions
  defdelegate card_value(game_state, card, trump_suit), to: Scoring
  defdelegate calculate_scores(game_state, tricks_won), to: Scoring
end
