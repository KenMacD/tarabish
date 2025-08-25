defmodule TarabishWeb.CardDebugLive do
  use TarabishWeb, :live_view

  alias Tarabish.Card
  alias TarabishWeb.Components.CardComponent

  def mount(_params, _session, socket) do
    # Define all possible card ranks and suits in the order they appear in the images
    ranks = [:ace, :king, :queen, :jack, 10, 9, 8, 7, 6]
    suits = [:clubs, :spades, :hearts, :diamonds]

    # Create all possible card combinations
    cards =
      for rank <- ranks,
          suit <- suits do
        %Card{suit: suit, rank: rank}
      end

    {:ok, assign(socket, :cards, cards)}
  end

  def render(assigns) do
    ~H"""
    <div class="p-8 bg-gray-100 min-h-screen">
      <h1 class="text-3xl font-bold mb-8 text-gray-800">Card Image Debug View</h1>
      <p class="mb-6 text-gray-700">
        This view shows all cards with their image representation to verify correct mapping.
      </p>

      <div class="grid grid-cols-1 md:grid-cols-2 lg:grid-cols-4 gap-6">
        <%= for card <- @cards do %>
          <div class="bg-white rounded-lg shadow-md p-4 flex flex-col items-center">
            <div class="mb-2">
              <CardComponent.card card={card} class="w-24 h-36" />
            </div>
            <div class="text-center">
              <p class="font-semibold text-gray-800">{card.rank} of {card.suit}</p>
              <p class="text-sm text-gray-600">Image: {card_image_name(card)}</p>
            </div>
          </div>
        <% end %>
      </div>
    </div>
    """
  end

  defp card_image_name(card) do
    card_num = card_number(card)
    "#{card_num}.png"
  end

  defp card_number(card) do
    # Calculate card number based on rank and suit
    # Based on visual inspection of the images, the order is:
    # A, K, Q, J, 10, 9, 8, 7, 6
    # Suits: C(1), S(2), H(3), D(4)
    rank_value =
      case card.rank do
        :ace -> 1
        :king -> 2
        :queen -> 3
        :jack -> 4
        10 -> 5
        9 -> 6
        8 -> 7
        7 -> 8
        6 -> 9
        # Default to Ace
        _ -> 1
      end

    suit_value =
      case card.suit do
        :clubs -> 1
        :spades -> 2
        :hearts -> 3
        :diamonds -> 4
        # Default to Clubs
        _ -> 1
      end

    # Each rank has 4 suits in order: Clubs, Spades, Hearts, Diamonds
    # (rank_value - 1) * 4 + suit_value
    (rank_value - 1) * 4 + suit_value
  end
end
