defmodule Tarabish.CardGame.PlayerManagement do
  @moduledoc """
  Module to handle player and observer management in the card game.
  """

  alias Tarabish.Player
  alias Tarabish.CardGame.GameState

  @doc """
  Get list of available seats.
  """
  @spec available_seats(GameState.t()) :: list(GameState.seat())
  def available_seats(game_state) do
    game_state.seats
    |> Enum.filter(fn {_seat, player} -> is_nil(player) end)
    |> Enum.map(fn {seat, _player} -> seat end)
  end

  @doc """
  Check if a seat is available.
  """
  @spec seat_available?(GameState.t(), GameState.seat()) :: boolean()
  def seat_available?(game_state, seat) do
    is_nil(game_state.seats[seat])
  end

  @doc """
  Add a player to a specific seat.
  """
  @spec add_player_to_seat(GameState.t(), String.t(), String.t(), GameState.seat()) ::
          GameState.t()
  def add_player_to_seat(game_state, player_id, player_name, seat) do
    if seat_available?(game_state, seat) and Enum.count(players(game_state)) < 4 do
      player = %Player{id: player_id, name: player_name, ready: false, seat: seat}
      updated_seats = Map.put(game_state.seats, seat, player)
      %{game_state | seats: updated_seats}
    else
      game_state
    end
  end

  @doc """
  Remove a player from the game.
  """
  @spec remove_player(GameState.t(), String.t()) :: GameState.t()
  def remove_player(game_state, player_id) do
    # Find the player's seat
    {seat, _player} =
      Enum.find(game_state.seats, fn {_seat, player} ->
        player && player.id == player_id
      end) || {nil, nil}

    if seat do
      # Remove player from their seat
      updated_seats = Map.put(game_state.seats, seat, nil)
      hands = Map.delete(game_state.hands, player_id)

      # If we're in the bidding or playing phase, reset to waiting
      # because we can't continue with fewer than 4 players
      case game_state.phase do
        :bidding ->
          Tarabish.CardGame.GameFlow.reset_to_waiting(%{
            game_state
            | seats: updated_seats,
              hands: hands
          })

        :playing ->
          Tarabish.CardGame.GameFlow.reset_to_waiting(%{
            game_state
            | seats: updated_seats,
              hands: hands
          })

        _ ->
          %{game_state | seats: updated_seats, hands: hands}
      end
    else
      game_state
    end
  end

  @doc """
  Toggle a player's ready status.
  """
  @spec toggle_player_ready(GameState.t(), String.t()) :: GameState.t()
  def toggle_player_ready(game_state, player_id) do
    updated_seats =
      Enum.into(game_state.seats, %{}, fn {seat, player} ->
        if player && player.id == player_id do
          {seat, %{player | ready: !player.ready}}
        else
          {seat, player}
        end
      end)

    %{game_state | seats: updated_seats}
  end

  @doc """
  Get all players in the game.
  """
  @spec players(GameState.t()) :: list(Player.t())
  def players(game_state) do
    game_state.seats
    |> Map.values()
    |> Enum.filter(&(&1 != nil))
  end

  @doc """
  Check if all players are ready.
  """
  @spec all_players_ready?(GameState.t()) :: boolean()
  def all_players_ready?(game_state) do
    players = players(game_state)
    length(players) == 4 and Enum.all?(players, & &1.ready)
  end

  @doc """
  Add an observer to the game.
  """
  @spec add_observer(GameState.t(), String.t(), String.t()) :: GameState.t()
  def add_observer(game_state, observer_id, observer_name) do
    %{
      game_state
      | observers: Map.put(game_state.observers, observer_id, observer_name)
    }
  end

  @doc """
  Remove an observer from the game.
  """
  @spec remove_observer(GameState.t(), String.t()) :: GameState.t()
  def remove_observer(game_state, observer_id) do
    %{
      game_state
      | observers: Map.delete(game_state.observers, observer_id)
    }
  end

  @doc """
  Get all observers in the game.
  """
  @spec observers(GameState.t()) :: map()
  def observers(game_state) do
    game_state.observers
  end

  @doc """
  Get total number of people (players + observers) in the game.
  """
  @spec total_people(GameState.t()) :: non_neg_integer()
  def total_people(game_state) do
    player_count = length(players(game_state))
    observer_count = map_size(game_state.observers)
    player_count + observer_count
  end
end
