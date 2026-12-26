#include "enumtest.h"

int color_code(int c) {
  switch (static_cast<Color>(c)) {
  case Red:
    return 100;
  case Green:
    return 200;
  case Blue:
    return 300;
  }
  return 0;
}
