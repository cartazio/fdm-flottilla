/* Actual native scalar and frame observations. Author: Carter Schonwald */
#include <stdio.h>
#include <stdarg.h>
#include <inttypes.h>
#include "msgblock.c"

void errorf(const char *fmt, ...) {
    va_list args;
    va_start(args, fmt);
    vfprintf(stderr, fmt, args);
    va_end(args);
    fputc('\n', stderr);
}

int main(void) {
    char kind;
    while (scanf(" %c", &kind) == 1) {
        if (kind == 'I') {
            int64_t value;
            uint8_t bytes[5];
            if (scanf("%" SCNi64, &value) != 1 || value < INT32_MIN || value > UINT32_MAX) return 2;
            uint8_t *end = encode_int(bytes, (uint32_t)value), *cursor = bytes;
            uint32_t decoded = parse_int(&cursor);
            if (cursor != end || decoded != (uint32_t)value) return 3;
            printf("I %u %td", decoded, end-bytes);
            for (uint8_t *p = bytes; p != end; ++p) printf(" %u", *p);
            putchar('\n');
        } else if (kind == 'F') {
            unsigned sequence, count;
            uint8_t bytes[64], need_sync = 0;
            if (scanf("%u %u", &sequence, &count) != 2 || sequence > 15 || count > 59) return 4;
            bytes[0] = count+5;
            bytes[1] = sequence | 0x10;
            for (unsigned i = 0; i < count; ++i) {
                unsigned value;
                if (scanf("%u", &value) != 1 || value > 255) return 5;
                bytes[i+2] = value;
            }
            uint16_t crc = msgblock_crc16_ccitt(bytes, count+2);
            bytes[count+2] = crc>>8;
            bytes[count+3] = crc;
            bytes[count+4] = MESSAGE_SYNC;
            if (msgblock_check(&need_sync, bytes, count+5) != (int)count+5) return 6;
            printf("F %u", count+5);
            for (unsigned i = 0; i < count+5; ++i) printf(" %u", bytes[i]);
            putchar('\n');
        } else return 7;
    }
    return feof(stdin) ? 0 : 8;
}
