defmodule TarabishWeb.CardGameLive do
  use TarabishWeb, :live_view

  alias Tarabish.GameManager
  alias Tarabish.GameServer
  alias Tarabish.CardGame

  def mount(%{"game_id" => game_id} = params, _session, socket) do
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

      # Check for auto-join parameters
      {player_id, player_name, updated_game_state} =
        case maybe_auto_join(game_id, params, updated_game_state) do
          {:ok, player_id, player_name, game_state} ->
            {player_id, player_name, game_state}

          :error ->
            {nil, nil, updated_game_state}
        end

      socket =
        socket
        |> assign(:game_id, game_id)
        |> assign(:game_state, updated_game_state)
        |> assign(:player_id, player_id)
        |> assign(:player_name, player_name)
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

  # Check for auto-join parameters and join/ready the player if provided
  defp maybe_auto_join(game_id, %{"seat" => seat_str, "name" => name} = params, game_state) do
    # Only allow auto-join in development environment
    if Mix.env() == :dev do
      seat = String.to_existing_atom(seat_str)

      # Check if seat is available
      if CardGame.seat_available?(game_state, seat) do
        # Generate a player ID
        player_id = generate_player_id()

        # Add player to game via GameServer
        updated_game_state = GameServer.add_player_to_seat(game_id, player_id, name, seat)

        # Monitor the player in the GameServer
        GameServer.monitor_player(game_id, player_id, self())

        # Broadcast the update to all connected clients for this specific game
        TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
          game_state: updated_game_state
        })

        # Auto-ready if requested
        final_game_state =
          if Map.get(params, "auto_ready", "false") == "true" do
            GameServer.toggle_player_ready(game_id, player_id)
          else
            updated_game_state
          end

        # Broadcast the update if we auto-readied
        if Map.get(params, "auto_ready", "false") == "true" do
          TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
            game_state: final_game_state
          })
        end

        {:ok, player_id, name, final_game_state}
      else
        # Seat is not available, but we might already be in the seat
        # Check if this player is already in this seat
        player = game_state.seats[seat]

        if player && player.name == name do
          # Player is already in this seat, auto-ready if requested
          final_game_state =
            if Map.get(params, "auto_ready", "false") == "true" && !player.ready do
              GameServer.toggle_player_ready(game_id, player.id)
            else
              game_state
            end

          # Broadcast the update if we auto-readied
          if Map.get(params, "auto_ready", "false") == "true" && !player.ready do
            TarabishWeb.Endpoint.broadcast("game:#{game_id}", "game_state_updated", %{
              game_state: final_game_state
            })
          end

          {:ok, player.id, name, final_game_state}
        else
          :error
        end
      end
    else
      :error
    end
  end

  defp maybe_auto_join(_game_id, _params, _game_state) do
    :error
  end

  def render(assigns) do
    # If player is seated, rotate the table so their seat is at the bottom
    rotated_seats =
      if assigns.player_id do
        player_seat = get_player_seat(assigns.game_state, assigns.player_id)
        rotate_seats_for_display(assigns.game_state.seats, player_seat)
      else
        # For observers, show north at the top
        %{
          top: %{seat: :north, player: assigns.game_state.seats.north},
          right: %{seat: :east, player: assigns.game_state.seats.east},
          bottom: %{seat: :south, player: assigns.game_state.seats.south},
          left: %{seat: :west, player: assigns.game_state.seats.west}
        }
      end

    assigns = assign(assigns, :rotated_seats, rotated_seats)

    ~H"""
    <div class="fixed inset-0 bg-green-700 overflow-hidden">
      <!-- Game phase indicator moved to top right -->
      <div class="absolute top-4 right-4 alert alert-info">
        <div>
          <span class="font-bold">Game Phase:</span>
          <span class="badge badge-primary">{@game_state.phase}</span>
        </div>
      </div>

      <div class="absolute inset-0 bg-green-800 rounded-full m-4 shadow-xl border-8 border-amber-800">
      </div>
      
    <!-- Table felt with player positions -->
      <div class="absolute inset-0 flex flex-col">
        <!-- Top player -->
        <div class="flex justify-center pt-4">
          <.table_player_seat
            player={@rotated_seats.top.player}
            seat={@rotated_seats.top.seat}
            current_player_id={@player_id}
            dealer={@game_state.dealer}
          />
        </div>

        <div class="flex flex-1">
          <!-- Left player -->
          <div class="flex items-center pl-4">
            <.table_player_seat
              player={@rotated_seats.left.player}
              seat={@rotated_seats.left.seat}
              current_player_id={@player_id}
              dealer={@game_state.dealer}
            />
          </div>
          
    <!-- Center game info -->
          <div class="flex-1 flex flex-col items-center justify-center relative">
            <!-- Trick cards displayed in a plus pattern -->
            <%= if @game_state.phase == :playing do %>
              <.trick_display game_state={@game_state} rotated_seats={@rotated_seats} />
            <% end %>

            <%= if @game_state.phase != :playing do %>
              <%= if @player_id && @game_state.phase != :playing do %>
                <.player_view
                  game_state={@game_state}
                  player_id={@player_id}
                  player_name={@player_name}
                />
              <% else %>
                <%= if !@player_id do %>
                  <.lobby_view game_state={@game_state} selected_seat={@selected_seat} />
                <% end %>
              <% end %>
            <% end %>
          </div>
          
    <!-- Right player -->
          <div class="flex items-center pr-4">
            <.table_player_seat
              player={@rotated_seats.right.player}
              seat={@rotated_seats.right.seat}
              current_player_id={@player_id}
              dealer={@game_state.dealer}
            />
          </div>
        </div>
        
    <!-- Bottom player (current player's seat) -->
        <div class="flex justify-center pb-4">
          <.table_player_seat
            player={@rotated_seats.bottom.player}
            seat={@rotated_seats.bottom.seat}
            current_player_id={@player_id}
            dealer={@game_state.dealer}
          />
        </div>
      </div>
      
    <!-- Player's hand at the bottom -->
      <%= if @player_id && (@game_state.phase == :dealt or @game_state.phase == :bidding or @game_state.phase == :playing) do %>
        <div class="absolute bottom-0 left-0 right-0 bg-amber-900 py-4 px-8 border-t-4 border-amber-700">
          <h3 class="text-xl font-medium mb-2 text-white text-center">Your Hand</h3>
          <div class="flex flex-wrap gap-2 justify-center">
            <%= for card <- get_player_hand(@game_state, @player_id) do %>
              <%= if @game_state.phase == :playing && @game_state.current_player == get_player_seat(@game_state, @player_id) do %>
                <!-- Current player's turn - show clickable cards -->
                <button
                  phx-click="play_card"
                  phx-value-card-suit={card.suit}
                  phx-value-card-rank={card.rank}
                  class="bg-white text-black rounded p-3 w-16 h-24 flex items-center justify-center border shadow-lg hover:bg-gray-100 transition-colors"
                >
                  <div class="text-center">
                    <div class="font-bold text-lg">{card_display(card)}</div>
                    <div class="text-xs mt-1">{suit_display(card)}</div>
                  </div>
                </button>
              <% else %>
                <!-- Not current player's turn or not playing phase - show non-clickable cards -->
                <div class="bg-white text-black rounded p-3 w-16 h-24 flex items-center justify-center border shadow-lg">
                  <div class="text-center">
                    <div class="font-bold text-lg">{card_display(card)}</div>
                    <div class="text-xs mt-1">{suit_display(card)}</div>
                  </div>
                </div>
              <% end %>
            <% end %>
          </div>
        </div>
      <% end %>
    </div>
    """
  end

  def lobby_view(assigns) do
    ~H"""
    <div class="bg-amber-900 rounded-box p-6 shadow-xl border-4 border-amber-700 max-w-2xl w-full">
      <h2 class="text-2xl font-semibold mb-4 text-center text-white">Join Game</h2>

      <div class="text-center mb-6">
        <p class="text-white">Click on an available seat at the table to join the game</p>
      </div>

      <%= if @selected_seat do %>
        <form phx-submit="join" class="max-w-md mx-auto">
          <div class="form-control mb-4">
            <label class="label">
              <span class="label-text text-white">Your Name</span>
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
        <%= if CardGame.available_seats(@game_state) == [] do %>
          <div class="alert alert-info">
            <span>Game is full. Please wait for a spot to open.</span>
          </div>
        <% end %>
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
    <div class="bg-amber-900 rounded-box p-6 shadow-xl border-4 border-amber-700 max-w-2xl w-full">
      <div class="flex justify-between items-center mb-4">
        <h2 class="text-2xl font-semibold text-white">Welcome, {@player_name}!</h2>
        <button phx-click="leave" class="btn btn-ghost text-white">Leave Game</button>
      </div>

      <div class="mb-6">
        <h3 class="text-xl font-medium mb-2 text-white">Game Status</h3>
        <div class="bg-amber-800 rounded-box p-4 text-center">
          <div class="mb-2">
            <span class="font-bold text-white">Phase:</span>
            <span class="badge badge-primary ml-2">{@game_state.phase}</span>
          </div>
          <%= if @game_state.phase == :waiting do %>
            <p class="text-white">Waiting for all players to be ready...</p>
          <% else %>
            <p class="text-white">Game in progress</p>
          <% end %>
        </div>
      </div>

      <div class="flex justify-center mb-6">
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

      <%= if @game_state.phase == :bidding and @game_state.current_bidder &&
            get_player_seat(@game_state, @player_id) == @game_state.current_bidder do %>
        <div class="mt-4 mb-6">
          <h3 class="text-xl font-medium mb-2 text-white">Choose Trump Suit</h3>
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

  def table_player_seat(assigns) do
    ~H"""
    <%= if @player do %>
      <div class="bg-amber-800 rounded-lg p-3 shadow-lg min-w-[120px] relative">
        <div class="flex flex-col items-center">
          <div class="avatar placeholder mb-2">
            <div class="bg-neutral text-neutral-content rounded-full w-10 h-10 flex items-center justify-center">
              <span class="text-sm leading-none flex items-center justify-center">
                {String.at(@player.name, 0)}
              </span>
            </div>
          </div>
          <p class="font-medium text-center text-white text-sm truncate max-w-[100px]">
            {if @player.id == @current_player_id, do: "(You) ", else: ""}{@player.name}
          </p>
          <p class="text-xs text-white opacity-70">{String.capitalize(to_string(@seat))} Position</p>
          <%= if @player.ready do %>
            <div class="mt-1 badge badge-success badge-xs">Ready</div>
          <% else %>
            <div class="mt-1 badge badge-ghost badge-xs">Not Ready</div>
          <% end %>
        </div>
        <%= if @dealer == @seat do %>
          <div class="absolute -top-2 -right-2 bg-red-500 text-white rounded-full w-6 h-6 flex items-center justify-center text-xs font-bold border-2 border-white">
            D
          </div>
        <% end %>
      </div>
    <% else %>
      <!-- Empty seat that can be clicked to join -->
      <button
        phx-click="select_seat"
        phx-value-seat={@seat}
        class="bg-amber-800 rounded-lg p-3 shadow-lg min-w-[120px] hover:bg-amber-700 transition-colors relative"
      >
        <div class="flex flex-col items-center opacity-70">
          <div class="avatar placeholder mb-2">
            <div class="bg-neutral text-neutral-content rounded-full w-10 h-10 flex items-center justify-center">
              <span class="text-sm leading-none flex items-center justify-center">
                {String.at(to_string(@seat), 0) |> String.upcase()}
              </span>
            </div>
          </div>
          <p class="font-medium text-center text-white text-sm">
            {String.capitalize(to_string(@seat))} Position
          </p>
          <p class="text-xs text-white">Click to join</p>
        </div>
        <%= if @dealer == @seat do %>
          <div class="absolute -top-2 -right-2 bg-red-500 text-white rounded-full w-6 h-6 flex items-center justify-center text-xs font-bold border-2 border-white">
            D
          </div>
        <% end %>
      </button>
    <% end %>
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

  def trick_display(assigns) do
    ~H"""
    <!-- Trick cards displayed in a plus pattern -->
    <div class="relative w-48 h-48">
      <!-- Top card (north) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.top.seat do %>
          <div class="absolute top-0 left-1/2 transform -translate-x-1/2 -translate-y-1/2 bg-white text-black rounded p-2 w-12 h-16 flex flex-col items-center justify-center border shadow">
            <div class="text-center">
              <div class="font-bold text-sm">{card_display(card)}</div>
              <div class="text-xs mt-1">{suit_display(card)}</div>
            </div>
          </div>
        <% end %>
      <% end %>
      
    <!-- Right card (east) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.right.seat do %>
          <div class="absolute right-0 top-1/2 transform translate-x-1/2 -translate-y-1/2 bg-white text-black rounded p-2 w-12 h-16 flex flex-col items-center justify-center border shadow">
            <div class="text-center">
              <div class="font-bold text-sm">{card_display(card)}</div>
              <div class="text-xs mt-1">{suit_display(card)}</div>
            </div>
          </div>
        <% end %>
      <% end %>
      
    <!-- Bottom card (south) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.bottom.seat do %>
          <div class="absolute bottom-0 left-1/2 transform -translate-x-1/2 translate-y-1/2 bg-white text-black rounded p-2 w-12 h-16 flex flex-col items-center justify-center border shadow">
            <div class="text-center">
              <div class="font-bold text-sm">{card_display(card)}</div>
              <div class="text-xs mt-1">{suit_display(card)}</div>
            </div>
          </div>
        <% end %>
      <% end %>
      
    <!-- Left card (west) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.left.seat do %>
          <div class="absolute left-0 top-1/2 transform -translate-x-1/2 -translate-y-1/2 bg-white text-black rounded p-2 w-12 h-16 flex flex-col items-center justify-center border shadow">
            <div class="text-center">
              <div class="font-bold text-sm">{card_display(card)}</div>
              <div class="text-xs mt-1">{suit_display(card)}</div>
            </div>
          </div>
        <% end %>
      <% end %>
      
    <!-- Center indicator -->
      <%= if !@game_state.trick || length(@game_state.trick) == 0 do %>
        <div class="absolute top-1/2 left-1/2 transform -translate-x-1/2 -translate-y-1/2 text-white opacity-50">
          <div class="text-center">
            <div class="text-sm">Waiting for cards</div>
            <div class="text-xs mt-1">
              Current player: {if @game_state.current_player,
                do: String.capitalize(to_string(@game_state.current_player)),
                else: "None"}
            </div>
          </div>
        </div>
      <% end %>
    </div>
    """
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

  # Make this function public for testing
  def rotate_seats_for_display(seats, player_seat) do
    case player_seat do
      :north ->
        # Player at north should be at bottom
        # Display order (clockwise from top): south, west, north, east
        %{
          top: %{seat: :south, player: seats.south},
          right: %{seat: :west, player: seats.west},
          bottom: %{seat: :north, player: seats.north},
          left: %{seat: :east, player: seats.east}
        }

      :east ->
        # Player at east should be at bottom
        # Display order (clockwise from top): west, north, east, south
        %{
          top: %{seat: :west, player: seats.west},
          right: %{seat: :north, player: seats.north},
          bottom: %{seat: :east, player: seats.east},
          left: %{seat: :south, player: seats.south}
        }

      :south ->
        # Player at south should be at bottom
        # Display order (clockwise from top): north, east, south, west
        %{
          top: %{seat: :north, player: seats.north},
          right: %{seat: :east, player: seats.east},
          bottom: %{seat: :south, player: seats.south},
          left: %{seat: :west, player: seats.west}
        }

      :west ->
        # Player at west should be at bottom
        # Display order (clockwise from top): east, north, west, south
        %{
          top: %{seat: :east, player: seats.east},
          right: %{seat: :south, player: seats.south},
          bottom: %{seat: :west, player: seats.west},
          left: %{seat: :north, player: seats.north}
        }

      _ ->
        # Default positioning
        %{
          top: %{seat: :north, player: seats.north},
          right: %{seat: :east, player: seats.east},
          bottom: %{seat: :south, player: seats.south},
          left: %{seat: :west, player: seats.west}
        }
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

  def handle_event("play_card", %{"card-suit" => suit_str, "card-rank" => rank_str}, socket) do
    player_id = socket.assigns.player_id
    game_id = socket.assigns.game_id

    # Get player's seat
    player_seat = get_player_seat(socket.assigns.game_state, player_id)

    if player_seat do
      # Convert suit and rank to atoms
      suit = String.to_existing_atom(suit_str)

      # Convert rank to atom or integer
      rank =
        case rank_str do
          "ace" -> :ace
          "king" -> :king
          "queen" -> :queen
          "jack" -> :jack
          _ -> String.to_integer(rank_str)
        end

      # Create card struct
      card = %Tarabish.CardGame.Card{suit: suit, rank: rank}

      # Play card via GameServer
      updated_game_state = GameServer.play_card(game_id, player_seat, card)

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
