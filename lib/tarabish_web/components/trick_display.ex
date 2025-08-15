defmodule TarabishWeb.Components.TrickDisplay do
  use Phoenix.Component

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
end
