defmodule TarabishWeb.Components.CardComponentTest do
  use TarabishWeb.ConnCase, async: true
  import Phoenix.LiveViewTest

  alias TarabishWeb.Components.CardComponent
  alias Tarabish.Card

  describe "card/1" do
    test "renders card with default class" do
      card = %Card{suit: :hearts, rank: :ace}
      assigns = %{card: card}

      html = render_component(&CardComponent.card/1, assigns)

      assert html =~ ~r|<img|
      assert html =~ ~r|src="/images/3\.png"|
      assert html =~ ~r|class="w-16 h-24"|
      assert html =~ ~r|alt="ace of hearts"|
    end

    test "renders card with custom class" do
      card = %Card{suit: :diamonds, rank: 9}
      assigns = %{card: card, class: "w-12 h-16"}

      html = render_component(&CardComponent.card/1, assigns)

      assert html =~ ~r|<img|
      assert html =~ ~r|src="/images/24\.png"|
      assert html =~ ~r|class="w-12 h-16"|
      assert html =~ ~r|alt="9 of diamonds"|
    end

    test "renders all card types correctly" do
      # Test a few different card combinations
      cards = [
        {%Card{suit: :clubs, rank: 7}, "/images/29.png", "7 of clubs"},
        {%Card{suit: :spades, rank: :king}, "/images/6.png", "king of spades"},
        {%Card{suit: :hearts, rank: :jack}, "/images/15.png", "jack of hearts"},
        {%Card{suit: :diamonds, rank: 10}, "/images/20.png", "10 of diamonds"}
      ]

      for {card, expected_src, expected_alt} <- cards do
        assigns = %{card: card}
        html = render_component(&CardComponent.card/1, assigns)

        assert html =~ ~r|<img|
        assert html =~ ~r|src="#{expected_src}"|
        assert html =~ ~r|alt="#{expected_alt}"|
      end
    end
  end

  describe "card_back/1" do
    test "renders card back with default class" do
      assigns = %{}

      html = render_component(&CardComponent.card_back/1, assigns)

      assert html =~ ~r|<img|
      assert html =~ ~r|src="/images/back\.png"|
      assert html =~ ~r|class="w-16 h-24"|
      assert html =~ ~r|alt="Card back"|
    end

    test "renders card back with custom class" do
      assigns = %{class: "w-12 h-16"}

      html = render_component(&CardComponent.card_back/1, assigns)

      assert html =~ ~r|<img|
      assert html =~ ~r|src="/images/back\.png"|
      assert html =~ ~r|class="w-12 h-16"|
      assert html =~ ~r|alt="Card back"|
    end
  end
end
