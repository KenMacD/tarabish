defmodule TarabishWeb.Components.TablePlayerSeat do
  use Phoenix.Component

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
end
