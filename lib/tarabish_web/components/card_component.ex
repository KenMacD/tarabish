defmodule TarabishWeb.Components.CardComponent do
  use Phoenix.Component

  def card(assigns) do
    ~H"""
    <img
      src={card_image_path(@card)}
      class={Map.get(assigns, :class, "w-16 h-24")}
      alt={card_alt_text(@card)}
    />
    """
  end

  def card_back(assigns) do
    ~H"""
    <img
      src="/images/back.png"
      class={Map.get(assigns, :class, "w-16 h-24")}
      alt="Card back"
    />
    """
  end

  defp card_image_path(card) do
    # Direct mapping of cards to image files
    card_num = card_number(card)
    "/images/#{card_num}.png"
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

  defp card_alt_text(card) do
    "#{card.rank} of #{card.suit}"
  end
end
