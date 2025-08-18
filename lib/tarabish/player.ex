defmodule Tarabish.Player do
  @moduledoc """
  Represents a player in the card game.
  """
  defstruct [:id, :name, :ready, :seat]

  @type t :: %__MODULE__{
          id: String.t(),
          name: String.t(),
          ready: boolean(),
          seat: Tarabish.CardGame.seat()
        }
end
