defmodule Tarabish.GameServer do
  use GenServer

  alias Tarabish.CardGame

  # Client API

  def start_link(_opts) do
    GenServer.start_link(__MODULE__, %{}, name: __MODULE__)
  end

  def get_game_state() do
    GenServer.call(__MODULE__, :get_game_state)
  end

  def add_player_to_seat(player_id, player_name, seat) do
    GenServer.call(__MODULE__, {:add_player_to_seat, player_id, player_name, seat})
  end

  def remove_player(player_id) do
    GenServer.call(__MODULE__, {:remove_player, player_id})
  end

  def toggle_player_ready(player_id) do
    GenServer.call(__MODULE__, {:toggle_player_ready, player_id})
  end

  def reset_game() do
    GenServer.call(__MODULE__, :reset_game)
  end

  # Server Callbacks

  @impl true
  def init(_state) do
    {:ok, %{game_state: CardGame.init_game()}}
  end

  @impl true
  def handle_call(:get_game_state, _from, state) do
    {:reply, state.game_state, state}
  end

  @impl true
  def handle_call({:add_player_to_seat, player_id, player_name, seat}, _from, state) do
    updated_game_state =
      CardGame.add_player_to_seat(state.game_state, player_id, player_name, seat)

    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:remove_player, player_id}, _from, state) do
    updated_game_state = CardGame.remove_player(state.game_state, player_id)

    # Reset the game phase if a player leaves after cards have been dealt
    updated_game_state =
      if updated_game_state.phase == :dealt do
        CardGame.reset_to_waiting(updated_game_state)
      else
        updated_game_state
      end

    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:toggle_player_ready, player_id}, _from, state) do
    # Toggle player ready status
    updated_game_state = CardGame.toggle_player_ready(state.game_state, player_id)

    # Check if all players are ready and deal cards if so
    updated_game_state =
      if CardGame.all_players_ready?(updated_game_state) and updated_game_state.phase == :waiting do
        CardGame.deal_cards(updated_game_state)
      else
        updated_game_state
      end

    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call(:reset_game, _from, _state) do
    new_game_state = CardGame.init_game()
    {:reply, new_game_state, %{game_state: new_game_state}}
  end
end
