defmodule TarabishWeb.Components.LobbyView do
  use Phoenix.Component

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
        <%= if Tarabish.CardGame.available_seats(@game_state) == [] do %>
          <div class="alert alert-info">
            <span>Game is full. Please wait for a spot to open.</span>
          </div>
        <% end %>
      <% end %>
    </div>
    """
  end
end
