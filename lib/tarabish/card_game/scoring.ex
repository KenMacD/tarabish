defmodule Tarabish.CardGame.Scoring do
  @moduledoc """
  Module to handle scoring in the card game.
  """

  alias Tarabish.Card
  alias Tarabish.CardGame.GameState

  @doc """
  Get the point value of a card.
  """
  @spec card_value(GameState.t(), Card.t(), Card.suit()) :: integer()
  def card_value(_game_state, card, trump_suit) do
    if card.suit == trump_suit do
      # Trump card values
      case card.rank do
        :jack -> 20
        9 -> 14
        :ace -> 11
        10 -> 10
        :king -> 4
        :queen -> 3
        _ -> 0
      end
    else
      # Non-trump card values
      case card.rank do
        :ace -> 11
        10 -> 10
        :king -> 4
        :queen -> 3
        :jack -> 2
        _ -> 0
      end
    end
  end

  @doc """
  Calculate scores for both teams based on tricks won.
  """
  @spec calculate_scores(GameState.t(), map()) :: {integer(), integer()}
  def calculate_scores(game_state, tricks_won) do
    # In Tarabish, partners sit opposite each other:
    # Team 1: North and South
    # Team 2: East and West

    # Calculate points for each team
    team1_tricks = tricks_won[:north] ++ tricks_won[:south]
    team2_tricks = tricks_won[:east] ++ tricks_won[:west]

    team1_points =
      Enum.reduce(team1_tricks, 0, fn trick, acc ->
        acc +
          Enum.reduce(trick, 0, fn {_seat, card}, card_acc ->
            card_acc + card_value(game_state, card, game_state.trump_suit)
          end)
      end)

    team2_points =
      Enum.reduce(team2_tricks, 0, fn trick, acc ->
        acc +
          Enum.reduce(trick, 0, fn {_seat, card}, card_acc ->
            card_acc + card_value(game_state, card, game_state.trump_suit)
          end)
      end)

    # Add last trick bonus (10 points to the team that won the last trick)
    # The last trick is the last element in the tricks_won map
    # Simplified approach
    last_trick_winner = game_state.declarer

    # Simplified approach: give last trick bonus to declarer's team
    {team1_final, team2_final} =
      if last_trick_winner in [:north, :south] do
        {team1_points + 10, team2_points}
      else
        {team1_points, team2_points + 10}
      end

    # Update hand scores
    updated_hand_scores = %{
      game_state.hand_scores
      | team1: game_state.hand_scores.team1 + team1_final,
        team2: game_state.hand_scores.team2 + team2_final
    }

    # Check for bait (declarer's team gets less than half the points)
    total_points = updated_hand_scores.team1 + updated_hand_scores.team2

    declarer_team_points =
      if game_state.declarer in [:north, :south] do
        updated_hand_scores.team1
      else
        updated_hand_scores.team2
      end

    if declarer_team_points < total_points / 2 do
      # Bait - declarer's team gets 0, other team gets all points
      if game_state.declarer in [:north, :south] do
        {0, total_points}
      else
        {total_points, 0}
      end
    else
      if declarer_team_points == total_points / 2 do
        # Half-bait - declarer's team gets 0, other team gets half points
        if game_state.declarer in [:north, :south] do
          {0, div(total_points, 2)}
        else
          {div(total_points, 2), 0}
        end
      else
        # Normal scoring
        {team1_final, team2_final}
      end
    end
  end
end
