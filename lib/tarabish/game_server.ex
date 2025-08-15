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

  def make_bid(game_id, seat, suit) do
    GenServer.call(via_tuple(game_id), {:make_bid, seat, suit})
  end

  def pass_bid(game_id, seat) do
    GenServer.call(via_tuple(game_id), {:pass_bid, seat})
  end

  def deal_remaining(game_id) do
    GenServer.call(via_tuple(game_id), :deal_remaining)
  end

  def monitor_player(game_id, player_id, pid) do
    GenServer.call(via_tuple(game_id), {:monitor_player, player_id, pid})
  end

  def monitor_observer(game_id, observer_id, pid) do
    GenServer.call(via_tuple(game_id), {:monitor_observer, observer_id, pid})
  end

  def play_card(game_id, seat, card) do
    GenServer.call(via_tuple(game_id), {:play_card, seat, card})
  end

  # Server Callbacks

  @impl true
  def init(opts) do
    game_id = Keyword.fetch!(opts, :game_id)

    {:ok,
     %{
       game_id: game_id,
       game_state: CardGame.init_game(),
       monitored_players: %{},
       monitored_observers: %{}
     }}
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
  def handle_call({:make_bid, seat, suit}, _from, state) do
    updated_game_state = CardGame.make_bid(state.game_state, seat, suit)
    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:pass_bid, seat}, _from, state) do
    updated_game_state = CardGame.pass_bid(state.game_state, seat)
    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call(:deal_remaining, _from, state) do
    updated_game_state = CardGame.deal_remaining(state.game_state)
    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:play_card, seat, card}, _from, state) do
    updated_game_state = CardGame.play_card(state.game_state, seat, card)

    # Broadcast the update to all connected clients for this specific game
    TarabishWeb.Endpoint.broadcast("game:#{state.game_id}", "game_state_updated", %{
      game_state: updated_game_state
    })

    {:reply, updated_game_state, %{state | game_state: updated_game_state}}
  end

  @impl true
  def handle_call({:monitor_player, player_id, pid}, _from, state) do
    # Monitor the player's LiveView process
    ref = Process.monitor(pid)

    # Store the monitor reference and player ID
    monitored_players = Map.put(state.monitored_players, ref, player_id)

    {:reply, :ok, %{state | monitored_players: monitored_players}}
  end

  @impl true
  def handle_call({:monitor_observer, observer_id, pid}, _from, state) do
    # Monitor the observer's LiveView process
    ref = Process.monitor(pid)

    # Store the monitor reference and observer ID
    monitored_observers = Map.put(state.monitored_observers, ref, observer_id)

    {:reply, :ok, %{state | monitored_observers: monitored_observers}}
  end

  @impl true
  def handle_info({:DOWN, ref, :process, _pid, _reason}, state) do
    # Check if this is a monitored player
    case Map.get(state.monitored_players, ref) do
      nil ->
        # Check if this is a monitored observer
        case Map.get(state.monitored_observers, ref) do
          nil ->
            # Not a monitored player or observer, ignore
            {:noreply, state}

          observer_id ->
            # Remove the observer from the game
            updated_game_state = CardGame.remove_observer(state.game_state, observer_id)

            # Remove the monitor reference
            monitored_observers = Map.delete(state.monitored_observers, ref)

            # Broadcast the update to all connected clients for this specific game
            TarabishWeb.Endpoint.broadcast("game:#{state.game_id}", "game_state_updated", %{
              game_state: updated_game_state
            })

            {:noreply,
             %{state | game_state: updated_game_state, monitored_observers: monitored_observers}}
        end

      player_id ->
        # Remove the player from the game
        updated_game_state = CardGame.remove_player(state.game_state, player_id)

        # Remove the monitor reference
        monitored_players = Map.delete(state.monitored_players, ref)

        # Reset the game phase if a player leaves during active gameplay
        # We reset for :dealt, :bidding, :dealing_remaining, and :playing phases
        # because the game cannot continue with fewer than 4 players
        updated_game_state =
          case updated_game_state.phase do
            phase when phase in [:dealt, :bidding, :dealing_remaining, :playing] ->
              CardGame.reset_to_waiting(updated_game_state)

            _ ->
              updated_game_state
          end

        # Broadcast the update to all connected clients for this specific game
        TarabishWeb.Endpoint.broadcast("game:#{state.game_id}", "game_state_updated", %{
          game_state: updated_game_state
        })

        {:noreply,
         %{state | game_state: updated_game_state, monitored_players: monitored_players}}
    end
  end

  # Private functions

  defp via_tuple(game_id) do
    {:via, Registry, {Tarabish.GameRegistry, game_id}}
  end
end
