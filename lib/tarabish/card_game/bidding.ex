defmodule Tarabish.CardGame.Bidding do
  @moduledoc """
  Module to handle bidding logic in the card game.
  """

  alias Tarabish.CardGame.GameState

  @doc """
  Player makes a bid (chooses a trump suit).
  """
  @spec make_bid(GameState.t(), GameState.seat(), Tarabish.Card.suit()) :: GameState.t()
  def make_bid(game_state, seat, suit) do
    # Verify it's the correct player's turn
    if game_state.current_bidder == seat do
      # Record who made the bid (the declarer)
      # Update the game state with the trump suit and move to dealing phase
      %{
        game_state
        | phase: :dealing_remaining,
          trump_suit: suit,
          declarer: seat,
          current_bidder: nil
      }
    else
      # Not this player's turn, return unchanged
      game_state
    end
  end

  @doc """
  Player passes on bidding.
  """
  @spec pass_bid(GameState.t(), GameState.seat()) :: GameState.t()
  def pass_bid(game_state, seat) do
    # Verify it's the correct player's turn
    if game_state.current_bidder == seat do
      # If the dealer is passing (and they're the current bidder), they're forced to choose
      if game_state.dealer == seat do
        # According to the rules, the dealer is forced to choose a trump suit
        # We'll keep it as the dealer's turn to bid
        game_state
      else
        # Regular player passing
        next_bidder = Tarabish.CardGame.GameFlow.next_seat(game_state.current_bidder)

        # If we've reached the dealer, they're forced to choose
        if next_bidder == game_state.dealer do
          %{game_state | current_bidder: next_bidder}
        else
          %{game_state | current_bidder: next_bidder}
        end
      end
    else
      # Not this player's turn, return unchanged
      game_state
    end
  end

  @doc """
  Check if it's a player's turn to bid.
  """
  @spec is_players_bid_turn?(GameState.t(), GameState.seat()) :: boolean()
  def is_players_bid_turn?(game_state, seat) do
    game_state.current_bidder == seat
  end
end
