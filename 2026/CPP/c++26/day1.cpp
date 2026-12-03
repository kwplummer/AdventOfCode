#include <algorithm>
#include <concepts>
#include <cstddef>
#include <fstream>
#include <functional>
#include <print>
#include <ranges>
#include <utility>
#include <vector>

namespace r = std::ranges;
namespace rv = std::views;

using Count = std::pair<int, std::size_t>;

auto solve(const std::strict_weak_order<std::size_t, std::size_t> auto &comparator) {
    std::ifstream in{"../../input/day1.txt"};
    auto nums = rv::istream<int>(in) | r::to<std::vector>();
    r::sort(nums);
    auto counts = nums
        | rv::chunk_by(std::equal_to{})
        | rv::transform([](auto&& chunk) { return std::pair{chunk.front(), static_cast<std::size_t>(r::distance(chunk))}; })
        | r::to<std::vector>();
    r::sort(counts, comparator, &Count::second);
    return r::fold_left(counts | rv::take(3) | rv::keys, 1LL, std::multiplies{});
}

int main() {
    std::println("Part 1: {}", solve(r::greater{}));
    std::println("Part 2: {}", solve(r::less{}));
}
