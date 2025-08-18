defmodule Tarabish.Card do
  @moduledoc """
  Represents a playing card.
  """
  defstruct [:suit, :rank]

  @type suit :: :hearts | :diamonds | :clubs | :spades
  @type rank :: 6..10 | :jack | :queen | :king | :ace
  @type t :: %__MODULE__{suit: suit(), rank: rank()}
end
