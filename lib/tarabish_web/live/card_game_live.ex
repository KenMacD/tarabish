defmodule TarabishWeb.CardGameLive do
  use TarabishWeb, :live_view

  alias Tarabish.GameManager
  alias Tarabish.GameServer
  alias Tarabish.CardGame

  def mount(%{"game_id" => game_id}, _session, socket) do
    # Check if the game exists
    if GameManager.game_exists?(game_id) do
      # Get the current game state from the GameServer
      game_state = GameServer.get_game_state(game_id)

      {observer_id, updated_game_state} =
        if connected?(socket) do
          # Subscribe to game updates for this specific game
          TarabishWeb.Endpoint.subscribe("game:#{game_id}")

          # Add observer to the game
          observer_id = generate_observer_id()
          observer_name = "Observer #{observer_id |> String.slice(0, 8)}"
          updated_game_state = GameServer.add_observer(game_id, observer_id, observer_name)

          # Monitor the observer in the GameServer
          GameServer.monitor_observer(game_id, observer_id, self())

          # Broadcast the update to all connected clients for this specific game
          TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
            game_state: updated_game_state
          })

          {observer_id, updated_game_state}
        else
          {nil, game_state}
        end

      socket =
        socket
        |> assign(:game_id, game_id)
        |> assign(:game_state, updated_game_state)
        |> assign(:player_id, nil)
        |> assign(:player_name, nil)
        |> assign(:selected_seat, nil)
        |> assign(:observer_id, observer_id)

      {:ok, socket}
    else
      # Game not found, redirect to create a new game
      {:ok, push_navigate(socket, to: "/games")}
    end
  end

  # Fallback for creating a new game
  def mount(_params, _session, socket) do
    case socket.assigns.live_action do
      :create ->
        # Create a new game
        case GameManager.create_game() do
          {:ok, game_id} ->
            # Redirect to the new game
            {:ok, push_navigate(socket, to: "/game/#{game_id}")}

          {:error, _reason} ->
            # Handle error - for now just show an error
            {:ok, socket |> put_flash(:error, "Failed to create game")}
        end

      _ ->
        # Default behavior - redirect to the game lobby
        {:ok, push_navigate(socket, to: "/games")}
    end
  end

  def render(assigns) do
    ~H"""
    <div class="max-w-4xl mx-auto p-4">
      <h1 class="text-3xl font-bold text-center mb-8">Tarabish Card Game</h1>

      <%= if @player_id do %>
        <.player_view game_state={@game_state} player_id={@player_id} player_name={@player_name} />
      <% else %>
        <.lobby_view game_state={@game_state} selected_seat={@selected_seat} />
      <% end %>
    </div>
    """
  end

  def lobby_view(assigns) do
    ~H"""
    <div class="bg-base-200 rounded-box p-6">
      <h2 class="text-2xl font-semibold mb-4">Join Game</h2>

      <div class="mb-6">
        <h3 class="text-xl font-medium mb-2">Table Seating</h3>
        <div class="grid grid-cols-3 gap-4 max-w-md mx-auto">
          <!-- North seat -->
          <div class="col-start-2">
            <.seat_view seat={:north} player={@game_state.seats.north} selected_seat={@selected_seat} />
          </div>
          
    <!-- West seat -->
          <div class="row-start-2">
            <.seat_view seat={:west} player={@game_state.seats.west} selected_seat={@selected_seat} />
          </div>
          
    <!-- East seat -->
          <div class="col-start-3 row-start-2">
            <.seat_view seat={:east} player={@game_state.seats.east} selected_seat={@selected_seat} />
          </div>
          
    <!-- South seat -->
          <div class="col-start-2 row-start-3">
            <.seat_view seat={:south} player={@game_state.seats.south} selected_seat={@selected_seat} />
          </div>
        </div>
      </div>

      <%= if @selected_seat do %>
        <form phx-submit="join" class="max-w-md mx-auto">
          <div class="form-control mb-4">
            <label class="label">
              <span class="label-text">Your Name</span>
            </label>
            <input
              type="text"
              name="name"
              placeholder="Enter your name"
              class="input input-bordered"
              required
            />
            <input type="hidden" name="seat" value={@selected_seat} />
          </div>
          <div class="flex justify-center gap-2">
            <button type="submit" class="btn btn-primary">
              Sit at {@selected_seat |> to_string() |> String.capitalize()} Seat
            </button>
            <button type="button" phx-click="clear_seat" class="btn btn-ghost">Cancel</button>
          </div>
        </form>
      <% else %>
        <div class="text-center">
          <p class="mb-4">Click on an available seat to join the game</p>
          <%= if CardGame.available_seats(@game_state) == [] do %>
            <div class="alert alert-info">
              <span>Game is full. Please wait for a spot to open.</span>
            </div>
          <% end %>
        </div>
      <% end %>
    </div>
    """
  end

  def seat_view(assigns) do
    ~H"""
    <%= if @player do %>
      <div class="bg-base-100 rounded-box p-4 flex flex-col items-center">
        <div class="avatar placeholder mb-2">
          <div class="bg-neutral text-neutral-content rounded-full w-12 h-12 flex items-center justify-center">
            <span class="text-lg leading-none flex items-center justify-center">
              {String.at(@player.name, 0)}
            </span>
          </div>
        </div>
        <p class="font-medium text-center">{@player.name}</p>
        <p class="text-sm opacity-70">{String.capitalize(to_string(@seat))} Seat</p>
        <%= if @player.ready do %>
          <div class="mt-2 badge badge-success">Ready</div>
        <% else %>
          <div class="mt-2 badge badge-ghost">Not Ready</div>
        <% end %>
      </div>
    <% else %>
      <button
        phx-click="select_seat"
        phx-value-seat={@seat}
        class={"bg-base-100 rounded-box p-4 flex flex-col items-center w-full h-full #{if @selected_seat == @seat, do: "border-2 border-primary", else: "hover:bg-base-300"}"}
      >
        <div class="avatar placeholder mb-2">
          <div class="bg-neutral text-neutral-content rounded-full w-12 h-12 flex items-center justify-center">
            <span class="text-lg leading-none flex items-center justify-center">
              {String.at(to_string(@seat), 0) |> String.upcase()}
            </span>
          </div>
        </div>
        <p class="font-medium">{String.capitalize(to_string(@seat))} Seat</p>
        <p class="text-sm opacity-70">Available</p>
      </button>
    <% end %>
    """
  end

  def player_view(assigns) do
    ~H"""
    <div class="bg-base-200 rounded-box p-6">
      <div class="flex justify-between items-center mb-6">
        <h2 class="text-2xl font-semibold">Welcome, {@player_name}!</h2>
        <button phx-click="leave" class="btn btn-ghost">Leave Game</button>
      </div>

      <div class="mb-6">
        <h3 class="text-xl font-medium mb-2">Table Seating</h3>
        <div class="grid grid-cols-3 gap-4 max-w-md mx-auto">
          <!-- North seat -->
          <div class="col-start-2">
            <.player_seat_view seat={:north} player={@game_state.seats.north} player_id={@player_id} />
          </div>
          
    <!-- West seat -->
          <div class="row-start-2">
            <.player_seat_view seat={:west} player={@game_state.seats.west} player_id={@player_id} />
          </div>
          
    <!-- East seat -->
          <div class="col-start-3 row-start-2">
            <.player_seat_view seat={:east} player={@game_state.seats.east} player_id={@player_id} />
          </div>
          
    <!-- South seat -->
          <div class="col-start-2 row-start-3">
            <.player_seat_view seat={:south} player={@game_state.seats.south} player_id={@player_id} />
          </div>
        </div>
      </div>

      <div class="mb-6">
        <h3 class="text-xl font-medium mb-2">Game Status</h3>
        <div class="bg-base-100 rounded-box p-4 text-center">
          <%= if @game_state.phase == :waiting do %>
            <p>Waiting for all players to be ready...</p>
          <% else %>
            <p>Game in progress</p>
          <% end %>
        </div>
      </div>

      <div class="flex justify-center">
        <%= if @game_state.phase == :waiting do %>
          <button phx-click="toggle_ready" class="btn btn-primary">
            <%= if player_ready?(@game_state, @player_id) do %>
              Not Ready
            <% else %>
              Ready
            <% end %>
          </button>
        <% end %>
      </div>

      <%= if @game_state.phase == :dealt or @game_state.phase == :bidding do %>
        <div class="mt-8">
          <h3 class="text-xl font-medium mb-2">Your Hand</h3>
          <div class="flex flex-wrap gap-2 justify-center">
            <%= for card <- get_player_hand(@game_state, @player_id) do %>
              <div class="bg-white text-black rounded p-3 w-16 h-24 flex items-center justify-center border">
                <div class="text-center">
                  <div class="font-bold text-lg">{card_display(card)}</div>
                  <div class="text-xs mt-1">{suit_display(card)}</div>
                </div>
              </div>
            <% end %>
          </div>
        </div>
      <% end %>

      <%= if @game_state.phase == :bidding and @game_state.current_bidder && 
            get_player_seat(@game_state, @player_id) == @game_state.current_bidder do %>
        <div class="mt-8">
          <h3 class="text-xl font-medium mb-2">Choose Trump Suit</h3>
          <div class="flex flex-wrap gap-2 justify-center">
            <button phx-click="make_bid" phx-value-suit="hearts" class="btn btn-primary">
              ♥ Hearts
            </button>
            <button phx-click="make_bid" phx-value-suit="diamonds" class="btn btn-primary">
              ♦ Diamonds
            </button>
            <button phx-click="make_bid" phx-value-suit="clubs" class="btn btn-primary">
              ♣ Clubs
            </button>
            <button phx-click="make_bid" phx-value-suit="spades" class="btn btn-primary">
              ♠ Spades
            </button>
            <button phx-click="pass_bid" class="btn btn-secondary">
              Pass
            </button>
          </div>
        </div>
      <% end %>
    </div>
    """
  end

  def player_seat_view(assigns) do
    ~H"""
    <div class={"bg-base-100 rounded-box p-4 flex flex-col items-center #{if @player && @player.id == @player_id, do: "border-2 border-primary", else: ""}"}>
      <%= if @player do %>
        <div class="avatar placeholder mb-2">
          <div class="bg-neutral text-neutral-content rounded-full w-12 h-12 flex items-center justify-center">
            <span class="text-lg leading-none flex items-center justify-center">
              {String.at(@player.name, 0)}
            </span>
          </div>
        </div>
        <p class="font-medium text-center">{@player.name}</p>
        <p class="text-sm opacity-70">{String.capitalize(to_string(@seat))} Seat</p>
        <%= if @player.ready do %>
          <div class="mt-2 badge badge-success">Ready</div>
        <% else %>
          <div class="mt-2 badge badge-ghost">Not Ready</div>
        <% end %>
      <% else %>
        <div class="avatar placeholder mb-2">
          <div class="bg-neutral text-neutral-content rounded-full w-12 h-12 flex items-center justify-center">
            <span class="text-lg leading-none flex items-center justify-center">
              {String.at(to_string(@seat), 0) |> String.upcase()}
            </span>
          </div>
        </div>
        <p class="font-medium">{String.capitalize(to_string(@seat))} Seat</p>
        <p class="text-sm opacity-70">Available</p>
      <% end %>
    </div>
    """
  end

  defp player_ready?(game_state, player_id) do
    players = CardGame.players(game_state)

    case Enum.find(players, &(&1.id == player_id)) do
      nil -> false
      player -> player.ready
    end
  end

  defp get_player_hand(game_state, player_id) do
    Map.get(game_state.hands, player_id, [])
  end

  defp card_display(card) do
    case card.rank do
      :ace -> "A"
      :king -> "K"
      :queen -> "Q"
      :jack -> "J"
      rank when is_integer(rank) -> rank
      _ -> "?"
    end
  end

  defp suit_display(card) do
    case card.suit do
      :hearts -> "♥"
      :diamonds -> "♦"
      :clubs -> "♣"
      :spades -> "♠"
    end
  end

  defp get_player_seat(game_state, player_id) do
    case Enum.find(game_state.seats, fn {_seat, player} ->
           player && player.id == player_id
         end) do
      {seat, _player} -> seat
      nil -> nil
    end
  end

  # Event handlers
  def handle_event("select_seat", %{"seat" => seat_str}, socket) do
    seat = String.to_existing_atom(seat_str)
    game_state = socket.assigns.game_state

    # Check if seat is available
    if CardGame.seat_available?(game_state, seat) do
      {:noreply, assign(socket, :selected_seat, seat)}
    else
      {:noreply, socket}
    end
  end

  def handle_event("clear_seat", _params, socket) do
    {:noreply, assign(socket, :selected_seat, nil)}
  end

  def handle_event("join", %{"name" => name, "seat" => seat_str}, socket) do
    player_id = generate_player_id()
    seat = String.to_existing_atom(seat_str)
    game_id = socket.assigns.game_id

    # Add player to game via GameServer
    updated_game_state = GameServer.add_player_to_seat(game_id, player_id, name, seat)

    # Monitor the player in the GameServer
    GameServer.monitor_player(game_id, player_id, self())

    # Broadcast the update to all connected clients for this specific game
    TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
      game_state: updated_game_state
    })

    {:noreply,
     socket
     |> assign(:game_state, updated_game_state)
     |> assign(:player_id, player_id)
     |> assign(:player_name, name)
     |> assign(:selected_seat, nil)}
  end

  def handle_event("leave", _params, socket) do
    player_id = socket.assigns.player_id
    game_id = socket.assigns.game_id

    # Remove player from game via GameServer
    updated_game_state = GameServer.remove_player(game_id, player_id)

    # Broadcast the update to all connected clients for this specific game
    TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
      game_state: updated_game_state
    })

    {:noreply,
     socket
     |> assign(:game_state, updated_game_state)
     |> assign(:player_id, nil)
     |> assign(:player_name, nil)}
  end

  def handle_event("toggle_ready", _params, socket) do
    player_id = socket.assigns.player_id
    game_id = socket.assigns.game_id

    # Toggle player ready status via GameServer
    updated_game_state = GameServer.toggle_player_ready(game_id, player_id)

    # Broadcast the update to all connected clients for this specific game
    TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
      game_state: updated_game_state
    })

    {:noreply, assign(socket, :game_state, updated_game_state)}
  end

  def handle_event("make_bid", %{"suit" => suit_str}, socket) do
    player_id = socket.assigns.player_id
    game_id = socket.assigns.game_id
    suit = String.to_existing_atom(suit_str)

    # Get player's seat
    player_seat = get_player_seat(socket.assigns.game_state, player_id)

    if player_seat do
      # Make bid via GameServer
      updated_game_state = GameServer.make_bid(game_id, player_seat, suit)

      # If we're now in the dealing_remaining phase, deal the remaining cards
      if updated_game_state.phase == :dealing_remaining do
        updated_game_state = GameServer.deal_remaining(game_id)

        # Broadcast the update to all connected clients for this specific game
        TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
          game_state: updated_game_state
        })

        {:noreply, assign(socket, :game_state, updated_game_state)}
      else
        # Broadcast the update to all connected clients for this specific game
        TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
          game_state: updated_game_state
        })

        {:noreply, assign(socket, :game_state, updated_game_state)}
      end
    else
      {:noreply, socket}
    end
  end

  def handle_event("pass_bid", _params, socket) do
    player_id = socket.assigns.player_id
    game_id = socket.assigns.game_id

    # Get player's seat
    player_seat = get_player_seat(socket.assigns.game_state, player_id)

    if player_seat do
      # Pass bid via GameServer
      updated_game_state = GameServer.pass_bid(game_id, player_seat)

      # Broadcast the update to all connected clients for this specific game
      TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
        game_state: updated_game_state
      })

      {:noreply, assign(socket, :game_state, updated_game_state)}
    else
      {:noreply, socket}
    end
  end

  # Handle broadcast messages
  def handle_info(%{topic: "game:" <> _game_id, payload: %{game_state: game_state}}, socket) do
    {:noreply, assign(socket, :game_state, game_state)}
  end

  defp generate_player_id() do
    :crypto.strong_rand_bytes(16) |> Base.encode16()
  end

  defp generate_observer_id() do
    "obs_" <> (:crypto.strong_rand_bytes(16) |> Base.encode16())
  end
end
