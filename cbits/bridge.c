// The per-event state machine: retunes notes through a table built by the
// Haskell side and spreads them over the MPE member channels. No I/O here.
#include "bridge.h"
#include <string.h>

#define MSG(status, a, b) ((uint32_t)(status) << 16 | (a) << 8 | (b))

// Output key << 14 | pitch bend for each input channel << 7 | key; negative
// where the pitch is outside the MIDI range.
static int32_t tuning[2048];

// The member channels (1-15) of the MPE lower zone.
static struct member {
    uint64_t used; // time of its last note on or note off
    int src;       // input channel << 7 | key of its sounding note, or -1
    int key;       // output key of that note
} members[16];
static uint64_t now;

// Loads a tuning table of 2048 entries and silences the state machine.
void mb_configure(const int32_t *table)
{
    memcpy(tuning, table, sizeof tuning);
    now = 0;
    for (int c = 1; c < 16; c++)
        members[c] = (struct member){0, -1, 0};
}

static int find(int src)
{
    for (int c = 1; c < 16; c++)
        if (members[c].src == src)
            return c;
    return 0;
}

static uint32_t release(int c, int velocity)
{
    members[c].src = -1;
    members[c].used = ++now;
    return MSG(0x80 | c, members[c].key, velocity);
}

// Orders free channels before sounding ones, each least recently used first.
static uint64_t rank(int c)
{
    return (uint64_t)(members[c].src >= 0) << 63 | members[c].used;
}

// Translates one message into up to MB_MAX_OUT; returns how many.
int mb_step(uint32_t m, uint32_t *out)
{
    int status = m >> 16 & 0xF0, d1 = m >> 8 & 0x7F, d2 = m & 0x7F;
    int src = (m >> 16 & 0x0F) << 7 | d1, n = 0, c;

    switch (status) {
    case 0x90:
        if (d2) {
            int32_t t = tuning[src];
            if (t < 0)
                break;
            if ((c = find(src))) // retriggered
                out[n++] = release(c, 64);
            // The free channel whose last note ended longest ago, so that
            // retuning it disturbs the most decayed release tail; with all 15
            // sounding, the oldest note is cut off.
            c = 1;
            for (int i = 2; i < 16; i++)
                if (rank(i) < rank(c))
                    c = i;
            if (members[c].src >= 0)
                out[n++] = release(c, 64);
            members[c] = (struct member){++now, src, t >> 14};
            out[n++] = MSG(0xE0 | c, t & 0x7F, t >> 7 & 0x7F);
            out[n++] = MSG(0x90 | c, t >> 14, d2);
            break;
        }
        d2 = 64; // a note on with velocity 0 is a note off
        // fall through
    case 0x80:
        if ((c = find(src)))
            out[n++] = release(c, d2);
        break;
    case 0xA0: // MPE has no polyphonic pressure; per-note pressure is channel pressure
        if ((c = find(src)))
            out[n++] = MSG(0xD0 | c, d2, 0);
        break;
    case 0xB0:
        if (d1 == 120 || d1 == 123) // all sound off, all notes off
            for (c = 1; c < 16; c++)
                if (members[c].src >= 0)
                    out[n++] = release(c, 0);
        // fall through
    default: // everything that is not a note goes to the master channel
        out[n++] = m & 0xF07F7F;
    }
    return n;
}
