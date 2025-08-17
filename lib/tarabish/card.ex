defmodule Card do
  @moduledoc """
  Represents a playing card.
  """
  defstruct [:suit, :rank]

  @type suit :: :hearts | :diamonds | :clubs | :spades
  @type rank :: :ace | 6..10 | :jack | :queen | :king
  @type t :: %__MODULE__{suit: suit(), rank: rank()}
end
