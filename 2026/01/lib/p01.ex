defmodule P01 do
  @moduledoc """
  AoC 2026 Day 1
  """

  def main(args) do
    case run(args) do
      {:error, code, msg} ->
        IO.puts(:stderr, "error: #{msg}")
        System.halt(code)
      :ok -> nil
    end
  end

  defp run([file]) do
    try do
      lines = File.stream!(file) |> Enum.map(&String.trim/1)

      occurrences = for line <- lines, reduce: %{} do
        acc -> Map.update(acc, String.to_integer(line), 1, & &1 + 1)
      end
        |> Enum.to_list()
        |> Enum.sort_by(&elem(&1, 1), :desc)
        |> Enum.map(&elem(&1, 0))

      part1 = occurrences |> Enum.take(3) |> Enum.reduce(&*/2)
      part2 = occurrences |> Enum.take(-3) |> Enum.reduce(&*/2)

      IO.puts("part1: #{part1}")
      IO.puts("part2: #{part2}")
    rescue
      e in File.Error -> {:error, 1, File.Error.message(e)}
      ArgumentError -> {:error, 1, "file is malformed"}
    end
  end

  defp run(_), do: {:error, 2, "wrong number of arguments"}
end
