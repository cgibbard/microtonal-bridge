#include <stdint.h>

// Channel voice messages are packed as status << 16 | data1 << 8 | data2.

#define MB_MAX_OUT 16 // most messages one input produces: 15 note offs and itself

void mb_configure(const int32_t *table);
int mb_step(uint32_t msg, uint32_t *out);
