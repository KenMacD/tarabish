defmodule TarabishWeb.PageControllerTest do
  use TarabishWeb.ConnCase

  test "GET / redirects to games lobby", %{conn: conn} do
    conn = get(conn, ~p"/")
    assert redirected_to(conn) == "/games"
  end
end
