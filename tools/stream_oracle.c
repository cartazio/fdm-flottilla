/* Actual native incremental frame recovery. Author: Carter Schonwald */
#include <stdio.h>
#include <stdarg.h>
#include <inttypes.h>
#include "msgblock.c"

void errorf(const char *fmt, ...) {
    va_list args;
    va_start(args, fmt); vfprintf(stderr, fmt, args); va_end(args);
    fputc('\n', stderr);
}

int main(void) {
    unsigned chunks;
    while (scanf("%u", &chunks) == 1) {
        uint8_t buffer[8192], need_sync=0;
        unsigned pending=0;
        uint64_t offset=0;
        for (unsigned chunk=0; chunk<chunks; ++chunk) {
            unsigned count;
            if (scanf("%u", &count) != 1 || count > sizeof(buffer)-pending) return 2;
            for (unsigned i=0; i<count; ++i) {
                unsigned byte;
                if (scanf("%u", &byte) != 1 || byte>255) return 3;
                buffer[pending+i]=byte;
            }
            pending += count;
            for (;;) {
                int result=msgblock_check(&need_sync, buffer, (int)pending);
                if (!result) break;
                unsigned consumed=(unsigned)(result<0 ? -result : result);
                if (consumed>pending) return 4;
                if (result>0) {
                    printf("F %" PRIu64 " %u", offset, consumed);
                    for (unsigned i=0; i<consumed; ++i) printf(" %u", buffer[i]);
                    putchar('\n');
                }
                offset += consumed;
                pending -= consumed;
                memmove(buffer, buffer+consumed, pending);
            }
        }
        printf("E %u %u", need_sync, pending);
        for (unsigned i=0; i<pending; ++i) printf(" %u", buffer[i]);
        putchar('\n');
    }
    return feof(stdin) ? 0 : 5;
}
