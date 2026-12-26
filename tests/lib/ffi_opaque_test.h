#ifndef FFI_OPAQUE_TEST_H
#define FFI_OPAQUE_TEST_H

typedef struct {
    int type;
    struct { int code; int value; } detail;
    void *data;
} Event;

/* Returns pointer to a static Event (for testing) */
Event* create_event(int type, int code, int value);

/* The length of the text an event's data points to */
int data_length(void *data);

#endif
