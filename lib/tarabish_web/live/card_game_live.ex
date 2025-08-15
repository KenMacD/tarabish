defmodule TarabishWeb.CardGameLive do
  use TarabishWeb, :live_view

  alias Tarabish.GameManager
  alias Tarabish.GameServer
  alias Tarabish.CardGame
  alias TarabishWeb.Components.TablePlayerSeat
  alias TarabishWeb.Components.TrickDisplay
  alias TarabishWeb.Components.LobbyView
  alias TarabishWeb.Components.PlayerView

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
          <TablePlayerSeat.table_player_seat
            player={@rotated_seats.top.player}
            seat={@rotated_seats.top.seat}
            current_player_id={@player_id}
            dealer={@game_state.dealer}
          />
        </div>

        <div class="flex flex-1">
          <!-- Left player -->
          <div class="flex items-center pl-4">
            <TablePlayerSeat.table_player_seat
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
              <TrickDisplay.trick_display game_state={@game_state} rotated_seats={@rotated_seats} />
            <% end %>

            <%= if @game_state.phase != :playing do %>
              <%= if @player_id && @game_state.phase != :playing do %>
                <PlayerView.player_view
                  game_state={@game_state}
                  player_id={@player_id}
                  player_name={@player_name}
                />
              <% else %>
                <%= if !@player_id do %>
                  <LobbyView.lobby_view game_state={@game_state} selected_seat={@selected_seat} />
                <% end %>
              <% end %>
            <% end %>
          </div>
          
    <!-- Right player -->
          <div class="flex items-center pr-4">
            <TablePlayerSeat.table_player_seat
              player={@rotated_seats.right.player}
              seat={@rotated_seats.right.seat}
              current_player_id={@player_id}
              dealer={@game_state.dealer}
            />
          </div>
        </div>
        
    <!-- Bottom player (current player's seat) -->
        <div class="flex justify-center pb-4">
          <TablePlayerSeat.table_player_seat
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

  defp get_player_seat(game_state, player_id) do
    case Enum.find(game_state.seats, fn {_seat, player} ->
           player && player.id == player_id
         end) do
      {seat, _player} -> seat
      nil -> nil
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
