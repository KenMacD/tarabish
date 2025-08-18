defmodule Tarabish.CardGame.GameState do
  @moduledoc """
  Module to handle the card game state structure and initialization.
  """

  alias Tarabish.Card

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
          deck: list(Card.t()),
          hands: map(),
          observers: map(),
          trump_suit: Card.suit() | nil,
          dealer: seat() | nil,
          current_bidder: seat() | nil,
          declarer: seat() | nil,
          current_player: seat() | nil,
          trick: list({seat(), Card.t()}) | nil,
          tricks_won: map(),
          team_scores: %{team1: integer(), team2: integer()},
          winner: :team1 | :team2 | nil,
          hand_scores: %{team1: integer(), team2: integer()},
          trick_number: integer(),
          runs: map() | nil,
          run_shown: boolean()
        }

  @doc """
  Initialize a new game state.
  """
  @spec init_game() :: t()
  def init_game() do
    %__MODULE__{
      phase: :waiting,
      seats: %{
        north: nil,
        south: nil,
        east: nil,
        west: nil
      },
      deck: Tarabish.CardGame.CardManagement.create_deck(),
      hands: %{},
      observers: %{},
      trump_suit: nil,
      dealer: nil,
      current_bidder: nil,
      declarer: nil,
      current_player: nil,
      trick: nil,
      tricks_won: %{
        north: [],
        south: [],
        east: [],
        west: []
      },
      team_scores: %{team1: 0, team2: 0},
      winner: nil,
      hand_scores: %{team1: 0, team2: 0},
      trick_number: 0,
      runs: nil,
      run_shown: false
    }
  end
end
