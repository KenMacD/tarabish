defmodule Tarabish.GameServer do
  use GenServer

  alias Tarabish.CardGame

  # Client API

  def start_link(opts) do
    game_id = Keyword.fetch!(opts, :game_id)
    GenServer.start_link(__MODULE__, opts, name: via_tuple(game_id))
  end

  def get_game_state(game_id) do
    GenServer.call(via_tuple(game_id), :get_game_state)
  end

  def add_player_to_seat(game_id, player_id, player_name, seat) do
    GenServer.call(via_tuple(game_id), {:add_player_to_seat, player_id, player_name, seat})
  end

  def remove_player(game_id, player_id) do
    GenServer.call(via_tuple(game_id), {:remove_player, player_id})
  end

  def toggle_player_ready(game_id, player_id) do
    GenServer.call(via_tuple(game_id), {:toggle_player_ready, player_id})
  end

  def add_observer(game_id, observer_id, observer_name) do
    GenServer.call(via_tuple(game_id), {:add_observer, observer_id, observer_name})
  end

  def remove_observer(game_id, observer_id) do
    GenServer.call(via_tuple(game_id), {:remove_observer, observer_id})
  end

  # Server Callbacks

  @impl true
  def init(opts) do
    game_id = Keyword.fetch!(opts, :game_id)
    {:ok, %{game_id: game_id, game_state: CardGame.init_game()}}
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

    # Check if the game is now empty and should be stopped
    should_stop = CardGame.players(updated_game_state) == []

    if should_stop do
      # Stop the game server after responding to the current call
      {:stop, :normal, updated_game_state, %{state | game_state: updated_game_state}}
    else
      {:reply, updated_game_state, %{state | game_state: updated_game_state}}
    end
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
  def handle_call({:add_observer, observer_id, observer_name}, _from, state) do
    updated_game_state = CardGame.add_observer(state.game_state, observer_id, observer_name)
    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:remove_observer, observer_id}, _from, state) do
    updated_game_state = CardGame.remove_observer(state.game_state, observer_id)
    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call(:reset_game, _from, _state) do
    new_game_state = CardGame.init_game()
    {:reply, new_game_state, %{game_state: new_game_state}}
  end

  # Private functions

  defp via_tuple(game_id) do
    {:via, Registry, {Tarabish.GameRegistry, game_id}}
  end
end
