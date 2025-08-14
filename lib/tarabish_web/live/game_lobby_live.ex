defmodule TarabishWeb.GameLobbyLive do
  use TarabishWeb, :live_view

  alias Tarabish.GameManager

  def mount(_params, _session, socket) do
    games = GameManager.list_active_games()

    if connected?(socket) do
      TarabishWeb.Endpoint.subscribe("game_lobby")
      # Subscribe to updates from all games
      Enum.each(games, fn game ->
        TarabishWeb.Endpoint.subscribe("game:#{game.id}")
      end)
    end

    {:ok, assign(socket, games: games)}
  end

  def render(assigns) do
    ~H"""
    <div class="max-w-4xl mx-auto p-4">
      <h1 class="text-3xl font-bold text-center mb-8">Game Lobby</h1>

      <div class="bg-base-200 rounded-box p-6 mb-8">
        <div class="flex justify-between items-center mb-6">
          <h2 class="text-2xl font-semibold">Active Games</h2>
          <button phx-click="create_game" class="btn btn-primary">
            Create New Game
          </button>
        </div>

        <%= if Enum.empty?(@games) do %>
          <div class="text-center py-8">
            <p class="text-lg mb-4">No active games found</p>
            <p class="text-base-content/70">Create a new game to get started!</p>
          </div>
        <% else %>
          <div class="overflow-x-auto">
            <table class="table w-full">
              <thead>
                <tr>
                  <th>Game ID</th>
                  <th>Players</th>
                  <th>Status</th>
                  <th>Actions</th>
                </tr>
              </thead>
              <tbody>
                <%= for game <- @games do %>
                  <tr>
                    <td class="font-mono"><%= game.id %></td>
                    <td><%= game.player_count %>/4 seated (<%= game.total_people %> total)</td>
                    <td>
                      <div class={"badge #{if game.status == :waiting, do: "badge-info", else: "badge-success"}"}>
                        <%= game.status %>
                      </div>
                    </td>
                    <td>
                      <.link navigate={"/game/#{game.id}"} class="btn btn-sm btn-primary">
                        Join
                      </.link>
                    </td>
                  </tr>
                <% end %>
              </tbody>
            </table>
          </div>
        <% end %>
      </div>

      <div class="text-center">
        <p class="text-base-content/70">
          Games are automatically cleaned up when they have no players.
        </p>
      </div>
    </div>
    """
  end

  def handle_event("create_game", _params, socket) do
    case GameManager.create_game() do
      {:ok, game_id} ->
        # Broadcast to update other lobby users
        TarabishWeb.Endpoint.broadcast("game_lobby", "game_created", %{game_id: game_id})

        # Redirect to the new game
        {:noreply, push_navigate(socket, to: "/game/#{game_id}")}

      {:error, _reason} ->
        {:noreply, put_flash(socket, :error, "Failed to create game")}
    end
  end

  # Handle broadcast messages
  def handle_info(%{topic: "game_lobby", payload: %{game_id: _game_id}}, socket) do
    # A new game was created, refresh the list
    games = GameManager.list_active_games()
    {:noreply, assign(socket, games: games)}
  end

  def handle_info(%{topic: "game:" <> _game_id, payload: %{game_state: _game_state}}, socket) do
    # A game was updated, refresh the list
    games = GameManager.list_active_games()
    {:noreply, assign(socket, games: games)}
  end

  def handle_info({:EXIT, _pid, :normal}, socket) do
    # A game process was terminated, refresh the list
    games = GameManager.list_active_games()
    {:noreply, assign(socket, games: games)}
  end
end