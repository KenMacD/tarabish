defmodule Tarabish.CardGame.GameFlow do
  @moduledoc """
  Module to handle game flow and phase transitions in the card game.
  """

  alias Tarabish.Player
  alias Tarabish.CardGame.GameState

  @doc """
  Deal cards to all players.
  """
  @spec deal_cards(GameState.t()) :: GameState.t()
  def deal_cards(game_state) do
    # Get all players
    players = Tarabish.CardGame.PlayerManagement.players(game_state)

    # Shuffle the deck
    shuffled_deck = Enum.shuffle(game_state.deck)

    # Deal 6 cards to each player
    {hands, remaining_deck} =
      Enum.reduce(players, {%{}, shuffled_deck}, fn player, {acc_hands, deck} ->
        {player_cards, remaining_deck} = Enum.split(deck, 6)
        {Map.put(acc_hands, player.id, player_cards), remaining_deck}
      end)

    # Determine the dealer - use existing dealer if set, otherwise randomly select one
    dealer =
      if game_state.dealer do
        game_state.dealer
      else
        case players do
          [] ->
            nil

          player_list ->
            # Randomly select a player from the list
            Enum.random(player_list).seat
        end
      end

    # Determine the first bidder (player to the left of the dealer)
    current_bidder = next_seat(dealer)

    # In Tarabish, the remaining 12 cards are stored as the deck for later dealing
    # Update game state - store the remaining cards in the deck field
    %{
      game_state
      | phase: :bidding,
        hands: hands,
        deck: remaining_deck,
        dealer: dealer,
        current_bidder: current_bidder,
        hand_scores: %{team1: 0, team2: 0},
        trick_number: 0,
        runs: nil,
        run_shown: false
    }
  end

  @doc """
  Reset game to waiting phase, keeping players but clearing hands and ready status.
  """
  @spec reset_to_waiting(GameState.t()) :: GameState.t()
  def reset_to_waiting(game_state) do
    # Reset to waiting phase, keep players but clear hands and ready status
    %{
      game_state
      | phase: :waiting,
        hands: %{},
        deck: Tarabish.CardGame.CardManagement.create_deck(),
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
        hand_scores: %{team1: 0, team2: 0},
        trick_number: 0,
        runs: nil,
        run_shown: false,
        seats:
          Enum.into(game_state.seats, %{}, fn {seat, player} ->
            if player do
              {seat, %{player | ready: false}}
            else
              {seat, player}
            end
          end)
    }
  end

  @doc """
  Deal the remaining cards to players.
  """
  @spec deal_remaining(GameState.t()) :: GameState.t()
  def deal_remaining(game_state) do
    # Verify we're in the correct phase
    if game_state.phase == :dealing_remaining do
      # Deal the remaining cards in groups of 3, starting left of the dealer
      remaining_cards = game_state.deck
      players = players_in_order(game_state)

      # Deal 3 cards to each player
      {updated_hands, _remaining_deck} =
        Enum.reduce(players, {game_state.hands, remaining_cards}, fn player, {hands, deck} ->
          if length(deck) >= 3 do
            {cards_for_player, remaining_deck} = Enum.split(deck, 3)
            updated_hand = Map.get(hands, player.id, []) ++ cards_for_player
            {Map.put(hands, player.id, updated_hand), remaining_deck}
          else
            {hands, deck}
          end
        end)

      # Initialize runs based on hands and trump suit
      runs = initialize_runs(updated_hands, game_state.trump_suit)

      # Move to playing phase and set the current player to the player left of the dealer
      first_player = next_seat(game_state.dealer)

      %{
        game_state
        | phase: :playing,
          hands: updated_hands,
          deck: [],
          current_player: first_player,
          trick: [],
          tricks_won: %{
            north: [],
            south: [],
            east: [],
            west: []
          },
          runs: runs
      }
    else
      # Not in the correct phase, return unchanged
      game_state
    end
  end

  @doc """
  Get players in seating order, starting left of the dealer.
  """
  @spec players_in_order(GameState.t()) :: list(Player.t())
  def players_in_order(game_state) do
    # Get players in clockwise order starting from the seat left of the dealer
    first_seat = next_seat(game_state.dealer)

    # Create the order of seats
    seat_order = [
      first_seat,
      next_seat(first_seat),
      next_seat(next_seat(first_seat)),
      next_seat(next_seat(next_seat(first_seat)))
    ]

    # Get players in that order
    Enum.map(seat_order, fn seat -> game_state.seats[seat] end)
    |> Enum.filter(&(&1 != nil))
  end

  @doc """
  Get the next seat in clockwise order.
  """
  @spec next_seat(GameState.seat() | nil) :: GameState.seat() | nil
  def next_seat(nil), do: nil
  def next_seat(:north), do: :east
  def next_seat(:east), do: :south
  def next_seat(:south), do: :west
  def next_seat(:west), do: :north

  @doc """
  Get the previous seat in counter-clockwise order.
  """
  @spec previous_seat(GameState.seat() | nil) :: GameState.seat() | nil
  def previous_seat(nil), do: nil
  def previous_seat(:north), do: :west
  def previous_seat(:west), do: :south
  def previous_seat(:south), do: :east
  def previous_seat(:east), do: :north

  # Helper function to initialize runs based on player hands and trump suit
  defp initialize_runs(_hands, _trump_suit) do
    # TODO: Implement run detection logic
    # For now, return an empty map
    %{}
  end
end
