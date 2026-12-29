#ifndef STRINGS_H
#define STRINGS_H
// The position of the lowest bit that is set, from 1; 0 when there is none
//@ ensures 0 <= \result && \result <= 32 && (\result == 0) == (x == 0);
//@ ensures (\result == 1) == (x % 1 == 0 && x % 2 != 0);
//@ ensures (\result == 2) == (x % 2 == 0 && x % 4 != 0);
//@ ensures (\result == 3) == (x % 4 == 0 && x % 8 != 0);
//@ ensures (\result == 4) == (x % 8 == 0 && x % 16 != 0);
//@ ensures (\result == 5) == (x % 16 == 0 && x % 32 != 0);
//@ ensures (\result == 6) == (x % 32 == 0 && x % 64 != 0);
//@ ensures (\result == 7) == (x % 64 == 0 && x % 128 != 0);
//@ ensures (\result == 8) == (x % 128 == 0 && x % 256 != 0);
//@ ensures (\result == 9) == (x % 256 == 0 && x % 512 != 0);
//@ ensures (\result == 10) == (x % 512 == 0 && x % 1024 != 0);
//@ ensures (\result == 11) == (x % 1024 == 0 && x % 2048 != 0);
//@ ensures (\result == 12) == (x % 2048 == 0 && x % 4096 != 0);
//@ ensures (\result == 13) == (x % 4096 == 0 && x % 8192 != 0);
//@ ensures (\result == 14) == (x % 8192 == 0 && x % 16384 != 0);
//@ ensures (\result == 15) == (x % 16384 == 0 && x % 32768 != 0);
//@ ensures (\result == 16) == (x % 32768 == 0 && x % 65536 != 0);
//@ ensures (\result == 17) == (x % 65536 == 0 && x % 131072 != 0);
//@ ensures (\result == 18) == (x % 131072 == 0 && x % 262144 != 0);
//@ ensures (\result == 19) == (x % 262144 == 0 && x % 524288 != 0);
//@ ensures (\result == 20) == (x % 524288 == 0 && x % 1048576 != 0);
//@ ensures (\result == 21) == (x % 1048576 == 0 && x % 2097152 != 0);
//@ ensures (\result == 22) == (x % 2097152 == 0 && x % 4194304 != 0);
//@ ensures (\result == 23) == (x % 4194304 == 0 && x % 8388608 != 0);
//@ ensures (\result == 24) == (x % 8388608 == 0 && x % 16777216 != 0);
//@ ensures (\result == 25) == (x % 16777216 == 0 && x % 33554432 != 0);
//@ ensures (\result == 26) == (x % 33554432 == 0 && x % 67108864 != 0);
//@ ensures (\result == 27) == (x % 67108864 == 0 && x % 134217728 != 0);
//@ ensures (\result == 28) == (x % 134217728 == 0 && x % 268435456 != 0);
//@ ensures (\result == 29) == (x % 268435456 == 0 && x % 536870912 != 0);
//@ ensures (\result == 30) == (x % 536870912 == 0 && x % 1073741824 != 0);
//@ ensures (\result == 31) == (x % 1073741824 == 0 && x % 2147483648 != 0);
//@ ensures (\result == 32) == (x % 2147483648 == 0 && x % 4294967296 != 0);
int ffs(int x);
#endif
