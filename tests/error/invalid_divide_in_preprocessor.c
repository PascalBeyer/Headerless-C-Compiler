// fail "Error at '1': Invalid signed divide 'LLONG_MIN/(-1)'."

#define s64_min (-9223372036854775807ll - 1)

#if s64_min / -1
#endif


