CXX     ?= g++
STD     := c++26
CXXFLAGS ?=
CXXFLAGS += -std=$(STD) -Wall -Wextra -O2

SRCS := $(wildcard *.cpp)
BINS := $(SRCS:.cpp=)

.PHONY: all clean
all: $(BINS)

%: %.cpp
	$(CXX) $(CXXFLAGS) $< -o $@

clean:
	rm -f $(BINS)
