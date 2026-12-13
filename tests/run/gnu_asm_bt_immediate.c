// run

// 'lock bts' (and friends) must keep the 'lock' prefix and must carry the
// immediate bit index after the ModRM/displacement bytes.
//
// The kernel's queued spinlock sets its PENDING bit with
// 'lock btsl $8, <lock word>' (arch/x86/include/asm/qspinlock.h,
// queued_fetch_set_pending_acquire). Without the prefix the update is not
// atomic, so two CPUs can both believe they own the pending bit; without the
// immediate the bit index is read from whatever byte follows the instruction.

static unsigned int word;

int main(void)
{
    char old;

    word = 0;

    asm volatile("lock btsl $0, %1; setc %0"
                 : "=q"(old), "+m"(word) : : "memory");
    if (old != 0 || word != 1) return 1;

    asm volatile("lock btsl $0, %1; setc %0"
                 : "=q"(old), "+m"(word) : : "memory");
    if (old != 1 || word != 1) return 2;

    asm volatile("lock btsl $8, %1; setc %0"
                 : "=q"(old), "+m"(word) : : "memory");
    if (old != 0 || word != 0x101) return 3;

    asm volatile("lock btsl $8, %1; setc %0"
                 : "=q"(old), "+m"(word) : : "memory");
    if (old != 1 || word != 0x101) return 4;

    /* The register-index form, as used by GEN_BINARY_RMWcc() operands. */
    word = 0;
    asm volatile("lock btsl %2, %1; setc %0"
                 : "=q"(old), "+m"(word) : "r"(3) : "memory");
    if (old != 0 || word != 8) return 5;

    asm volatile("lock btrl $3, %1; setc %0"
                 : "=q"(old), "+m"(word) : : "memory");
    if (old != 1 || word != 0) return 6;

    return 0;
}
