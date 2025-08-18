defmodule Tarabish.CardGame.CardManagement do
  @moduledoc """
  Module to handle card-related operations in the card game.
  """

  alias Tarabish.Card

  @doc """
  Create a Tarabish deck (36 cards with 6 through Ace of each suit).
  """
  @spec create_deck() :: list(Card.t())
  def create_deck() do
    suits = [:hearts, :diamonds, :clubs, :spades]
    # Tarabish uses cards 6 through Ace only
    ranks = [6, 7, 8, 9, 10, :jack, :queen, :king, :ace]

    for suit <- suits, rank <- ranks do
      %Card{suit: suit, rank: rank}
    end
  end
end
