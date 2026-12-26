#pragma once

// Values are neither contiguous nor starting from zero.
enum Color { Red = 2, Green = 4, Blue = 8 };

enum Level { Low = -1, High = 1 };

int color_code(int c);
