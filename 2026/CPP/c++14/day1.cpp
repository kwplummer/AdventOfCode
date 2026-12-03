#include <algorithm>
#include <fstream>
#include <iostream>
#include <map>
#include <utility>
#include <vector>

template<typename T>
void solve(const T &comparator)
{
    std::fstream input;
    input.open("../../input/day1.txt");

    std::map<int, int> counts;
    int line;
    while (input >> line)
    {
        counts[line]++;
    }
    std::vector<std::pair<int, int>> sorted(counts.begin(), counts.end());
    std::sort(sorted.begin(), sorted.end(), comparator);

    std::cout << sorted[0].first * sorted[1].first * sorted[2].first << std::endl;
}

int main()
{
    solve([](const auto &l, const auto &r) {return l.second > r.second;});
    solve([](const auto &l, const auto &r) {return l.second < r.second;});
    return 0;
}
