defmodule TarabishWeb.Components.TrickDisplay do
  use Phoenix.Component

  alias TarabishWeb.Components.CardComponent

  def trick_display(assigns) do
    ~H"""
    <!-- Trick cards displayed in a plus pattern -->
    <div class="relative w-48 h-48">
      <!-- Top card (north) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.top.seat do %>
          <div class="absolute top-0 left-1/2 transform -translate-x-1/2 -translate-y-1/2">
            <CardComponent.card card={card} class="w-12 h-16" />
          </div>
        <% end %>
      <% end %>
      
    <!-- Right card (east) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.right.seat do %>
          <div class="absolute right-0 top-1/2 transform translate-x-1/2 -translate-y-1/2">
            <CardComponent.card card={card} class="w-12 h-16" />
          </div>
        <% end %>
      <% end %>
      
    <!-- Bottom card (south) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.bottom.seat do %>
          <div class="absolute bottom-0 left-1/2 transform -translate-x-1/2 translate-y-1/2">
            <CardComponent.card card={card} class="w-12 h-16" />
          </div>
        <% end %>
      <% end %>
      
    <!-- Left card (west) -->
      <%= for {seat, card} <- @game_state.trick || [] do %>
        <%= if seat == @rotated_seats.left.seat do %>
          <div class="absolute left-0 top-1/2 transform -translate-x-1/2 -translate-y-1/2">
            <CardComponent.card card={card} class="w-12 h-16" />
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
end
