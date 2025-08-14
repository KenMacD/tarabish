defmodule TarabishWeb.GameLobbyLive do
  use TarabishWeb, :live_view

  alias Tarabish.GameManager

  def mount(_params, _session, socket) do
    games = GameManager.list_active_games() |> Enum.sort_by(&extract_game_number/1)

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
        <h2 class="text-2xl font-semibold mb-6">Active Games</h2>

        <%= if Enum.empty?(@games) do %>
          <div class="text-center py-8">
            <p class="text-lg mb-4">No active games found</p>
            <p class="text-base-content/70">Please wait for games to be created.</p>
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
                    <td class="font-mono">{game.id}</td>
                    <td>{game.player_count}/4 seated ({game.total_people} total)</td>
                    <td>
                      <div class={"badge #{if game.status == :waiting, do: "badge-info", else: "badge-success"}"}>
                        {game.status}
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

  def handle_info(%{topic: "game_lobby", payload: %{game_id: _game_id}}, socket) do
    # A new game was created, refresh the list
    games = GameManager.list_active_games() |> Enum.sort_by(&extract_game_number/1)
    {:noreply, assign(socket, games: games)}
  end

  def handle_info(%{topic: "game:" <> _game_id, payload: %{game_state: _game_state}}, socket) do
    # A game was updated, refresh the list
    games = GameManager.list_active_games() |> Enum.sort_by(&extract_game_number/1)
    {:noreply, assign(socket, games: games)}
  end

  def handle_info({:EXIT, _pid, :normal}, socket) do
    # A game process was terminated, refresh the list
    games = GameManager.list_active_games() |> Enum.sort_by(&extract_game_number/1)
    {:noreply, assign(socket, games: games)}
  end

  defp extract_game_number(game) do
    case Regex.run(~r/game-(\d+)/, game.id) do
      [_, number] -> String.to_integer(number)
      _ -> 0
    end
  end
end
