// ALSA sequencer I/O: the loop that feeds the state machine in bridge.c.
#define _GNU_SOURCE // strcasestr
#include "bridge.h"
#include <alsa/asoundlib.h>
#include <errno.h>
#include <stdio.h>
#include <string.h>

#define NAME "MicrotonalBridge"

static snd_seq_t *seq;
static int in_port, out_port;

int mb_open(void)
{
    int r = snd_seq_open(&seq, "default", SND_SEQ_OPEN_DUPLEX, 0);
    if (r < 0)
        return r;
    snd_seq_set_client_name(seq, NAME);
    unsigned type = SND_SEQ_PORT_TYPE_MIDI_GENERIC | SND_SEQ_PORT_TYPE_APPLICATION;
    // full names: hosts such as JUCE list a device by its port name alone
    in_port = snd_seq_create_simple_port(
        seq, NAME " in", SND_SEQ_PORT_CAP_WRITE | SND_SEQ_PORT_CAP_SUBS_WRITE, type);
    out_port = snd_seq_create_simple_port(
        seq, NAME " out", SND_SEQ_PORT_CAP_READ | SND_SEQ_PORT_CAP_SUBS_READ, type);
    return in_port < 0 ? in_port : out_port < 0 ? out_port : 0;
}

// Walks the ports other clients send MIDI from. Without a name, prints them;
// with one, connects the first whose client or port name contains it, case
// ignored, to the input port.
static int scan(const char *name)
{
    const unsigned readable = SND_SEQ_PORT_CAP_READ | SND_SEQ_PORT_CAP_SUBS_READ;
    snd_seq_client_info_t *client;
    snd_seq_port_info_t *port;
    snd_seq_client_info_alloca(&client);
    snd_seq_port_info_alloca(&port);
    snd_seq_client_info_set_client(client, -1);
    while (snd_seq_query_next_client(seq, client) >= 0) {
        int id = snd_seq_client_info_get_client(client);
        const char *client_name = snd_seq_client_info_get_name(client);
        if (id == SND_SEQ_CLIENT_SYSTEM || id == snd_seq_client_id(seq))
            continue;
        snd_seq_port_info_set_client(port, id);
        snd_seq_port_info_set_port(port, -1);
        while (snd_seq_query_next_port(seq, port) >= 0) {
            const char *port_name = snd_seq_port_info_get_name(port);
            if ((snd_seq_port_info_get_capability(port) & readable) != readable)
                continue;
            if (!name) {
                printf("%s: %s\n", client_name, port_name);
            } else if (strcasestr(client_name, name) || strcasestr(port_name, name)) {
                fprintf(stderr, NAME ": input from %s: %s\n", client_name, port_name);
                return snd_seq_connect_from(seq, in_port, id, snd_seq_port_info_get_port(port));
            }
        }
    }
    return name ? -ENODEV : 0;
}

void mb_list(void)
{
    scan(NULL);
    fflush(stdout);
}

int mb_connect(const char *name)
{
    return scan(name);
}

static void to_subscribers(snd_seq_event_t *ev)
{
    snd_seq_ev_set_source(ev, out_port);
    snd_seq_ev_set_subs(ev);
    snd_seq_ev_set_direct(ev);
}

// Queues a packed message; nothing is delivered until the output is drained.
static void emit(uint32_t m)
{
    int ch = m >> 16 & 0x0F, a = m >> 8 & 0x7F, b = m & 0x7F;
    snd_seq_event_t ev;
    snd_seq_ev_clear(&ev);
    to_subscribers(&ev);
    switch (m >> 16 & 0xF0) {
    case 0x80: snd_seq_ev_set_noteoff(&ev, ch, a, b); break;
    case 0x90: snd_seq_ev_set_noteon(&ev, ch, a, b); break;
    case 0xB0: snd_seq_ev_set_controller(&ev, ch, a, b); break;
    case 0xC0: snd_seq_ev_set_pgmchange(&ev, ch, a); break;
    case 0xD0: snd_seq_ev_set_chanpress(&ev, ch, a); break;
    case 0xE0: snd_seq_ev_set_pitchbend(&ev, ch, (b << 7 | a) - 8192); break;
    default: return;
    }
    snd_seq_event_output(seq, &ev);
}

static void translate(int status, int channel, int a, int b)
{
    uint32_t out[MB_MAX_OUT];
    int n = mb_step((status | (channel & 0x0F)) << 16 | (a & 0x7F) << 8 | (b & 0x7F), out);
    for (int i = 0; i < n; i++)
        emit(out[i]);
    if (n)
        snd_seq_drain_output(seq);
}

// Bridges until reading fails; returns -errno (-EINTR on a signal). `init` is
// sent to whatever connects to the output port.
int mb_run(const uint32_t *init, int init_len)
{
    for (;;) {
        snd_seq_event_t *ev;
        int r = snd_seq_event_input(seq, &ev);
        if (r == -ENOSPC) // input overrun: events were lost, keep going
            continue;
        if (r < 0)
            return r;
        const snd_seq_ev_note_t *n = &ev->data.note;
        const snd_seq_ev_ctrl_t *c = &ev->data.control;
        switch (ev->type) {
        case SND_SEQ_EVENT_NOTEON:
            translate(0x90, n->channel, n->note, n->velocity);
            break;
        case SND_SEQ_EVENT_NOTEOFF:
            translate(0x80, n->channel, n->note, n->velocity);
            break;
        case SND_SEQ_EVENT_KEYPRESS:
            translate(0xA0, n->channel, n->note, n->velocity);
            break;
        case SND_SEQ_EVENT_CONTROLLER:
            translate(0xB0, c->channel, c->param, c->value);
            break;
        case SND_SEQ_EVENT_PGMCHANGE:
            translate(0xC0, c->channel, c->value, 0);
            break;
        case SND_SEQ_EVENT_CHANPRESS:
            translate(0xD0, c->channel, c->value, 0);
            break;
        case SND_SEQ_EVENT_PITCHBEND:
            translate(0xE0, c->channel, c->value + 8192, (c->value + 8192) >> 7);
            break;
        case SND_SEQ_EVENT_PORT_SUBSCRIBED:
            if (ev->data.connect.sender.client == snd_seq_client_id(seq) &&
                ev->data.connect.sender.port == out_port) {
                for (int i = 0; i < init_len; i++)
                    emit(init[i]);
                snd_seq_drain_output(seq);
            }
            break;
        case SND_SEQ_EVENT_PORT_UNSUBSCRIBED:
            break;
        default: // sysex, clock, transport, ...: pass through untouched
            to_subscribers(ev);
            snd_seq_event_output_direct(seq, ev);
        }
    }
}

// Stops whatever is still sounding, then disconnects.
void mb_close(void)
{
    translate(0xB0, 0, 123, 0);
    snd_seq_close(seq);
}
