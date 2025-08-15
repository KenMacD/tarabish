defmodule TarabishWeb.Components.PlayerView do
  use Phoenix.Component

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

  defp player_ready?(game_state, player_id) do
    players = Tarabish.CardGame.players(game_state)

    case Enum.find(players, &(&1.id == player_id)) do
      nil -> false
      player -> player.ready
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
end
