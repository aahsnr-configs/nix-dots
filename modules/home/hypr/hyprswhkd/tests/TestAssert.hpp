#pragma once

#include <cstdlib>
#include <iostream>

#define CHECK(expr)                                                                                               \
    do {                                                                                                          \
        if (!(expr)) {                                                                                            \
            std::cerr << "CHECK FAILED: " << #expr << " at " << __FILE__ << ":" << __LINE__ << "\n";              \
            std::abort();                                                                                         \
        }                                                                                                         \
    } while (false)
