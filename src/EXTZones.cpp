#include <EXTZones.h>
#include <Log.h>

#include <cstdio>
#include <cstdlib>
#include <cstring>

#ifdef _WIN32
#include <malloc.h>  // _aligned_malloc / _aligned_free
#endif

// In an ASan build, zone memory outside live allocations (free space, each
// allocation's header and its rounding padding) is poisoned, so an xtlang
// write past the end of a zalloc'd block is reported rather than landing in
// the next one. The size word just before each payload stays readable for
// llvm_zone_ptr_size.
#ifdef EXTEMPORE_ASAN
#include <sanitizer/asan_interface.h>
#define ZONE_POISON(addr, size) ASAN_POISON_MEMORY_REGION(addr, size)
#define ZONE_UNPOISON(addr, size) ASAN_UNPOISON_MEMORY_REGION(addr, size)
#else
#define ZONE_POISON(addr, size) ((void)(addr), (void)(size))
#define ZONE_UNPOISON(addr, size) ((void)(addr), (void)(size))
#endif

constexpr bool DEBUG_ZONE_ALLOC = false;
constexpr bool DEBUG_ZONE_STACK = false;

thread_local llvm_zone_stack* tls_llvm_zone_stack = nullptr;

namespace extemp::zones {

void* aligned_malloc(size_t Size, size_t Align) {
#ifdef _WIN32
    return _aligned_malloc(Size, Align);
#else
    // aligned_alloc wants a size which is a multiple of the alignment
    return std::aligned_alloc(Align, (Size + Align - 1) & ~(Align - 1));
#endif
}

void aligned_free(void* Ptr) {
#ifdef _WIN32
    _aligned_free(Ptr);
#else
    std::free(Ptr);
#endif
}

llvm_zone_t* llvm_zone_create(uint64_t size) {
    auto zone(reinterpret_cast<llvm_zone_t*>(malloc(sizeof(llvm_zone_t))));
    if (!zone) [[unlikely]] {
        abort();  // in case a leak can be analyzed post-mortem
    }
    zone->memory = size ? aligned_malloc(size_t(size), LLVM_ZONE_ALIGN) : nullptr;
    zone->mark = 0;
    zone->offset = 0;
    if (!zone->memory) [[unlikely]] {
        size = 0;
    }
    zone->size = size;
    if (zone->memory) {
        ZONE_POISON(zone->memory, size_t(size));
    }
    zone->cleanup_hooks = nullptr;
    zone->memories = nullptr;
    return zone;
}

EXPORT void llvm_zone_destroy(llvm_zone_t* Zone) {
    if constexpr (DEBUG_ZONE_ALLOC) {
        log::trace(log::zone, "destroying zone {:p}: memory {:p}, offset {}, size {}",
                   static_cast<const void*>(Zone), static_cast<const void*>(Zone->memory),
                   Zone->offset, Zone->size);
    }
    if (Zone->memories) {
        llvm_zone_destroy(Zone->memories);
    }
    if (Zone->memory) {
        ZONE_UNPOISON(Zone->memory, size_t(Zone->size));
    }
    aligned_free(Zone->memory);
    free(Zone);
}

llvm_zone_t* llvm_zone_reset(llvm_zone_t* Zone) {
    // only the part handed out needs poisoning again: the audio callbacks
    // reset their zone after every sample, so the whole block would be slow
    if (Zone->memory) {
        ZONE_POISON(Zone->memory, size_t(Zone->offset));
    }
    Zone->offset = 0;
    return Zone;
}

namespace {

// Every allocation is laid out as [header: LLVM_ZONE_ALIGN bytes][payload],
// rounded up as a whole to a multiple of LLVM_ZONE_ALIGN; the header's last
// eight bytes hold the payload size, for llvm_zone_ptr_size. The footprint is
// computed once, up front, and both the capacity check and the memset use that
// same number -- checking the unrounded size and then rounding up is how the
// old allocator wrote past the end of a nearly-full zone.
uint64_t zone_footprint(uint64_t size) {
    // Refuse sizes that would wrap when the header and padding are added.
    if (size > UINT64_MAX - LLVM_ZONE_ALIGN - LLVM_ZONE_ALIGNPAD) [[unlikely]] {
        log::error(log::zone, "zone allocation of {} bytes is not representable", size);
        log::flush();
        fflush(nullptr);
        abort();
    }
    return (size + LLVM_ZONE_ALIGN + LLVM_ZONE_ALIGNPAD) & ~LLVM_ZONE_ALIGNPAD;
}

// Grow `zone` so that at least `footprint` bytes are free. The current memory
// block is pushed onto the zone's `memories` chain (so pointers handed out from
// it stay valid) and a fresh, larger block becomes the active one.
void zone_extend(llvm_zone_t* zone, uint64_t footprint) {
    const bool iszero = !zone->size;
    uint64_t new_size = zone->size > footprint ? zone->size : footprint;
    if (new_size > UINT64_MAX / 2) [[unlikely]] {
        log::error(log::zone, "zone {:p} cannot grow to hold {} bytes",
                   static_cast<const void*>(zone), footprint);
        log::flush();
        fflush(nullptr);
        abort();
    }
    new_size *= 2;  // keep doubling zone size for each new allocation
    if (new_size < 1024) {
        new_size = 1024;  // allocate a min size of 1024 bytes
    }
    llvm_zone_t* newzone = llvm_zone_create(new_size);
    if (!newzone->memory) [[unlikely]] {
        free(newzone);
        log::error(log::zone, "zone {:p} is out of memory growing to {} bytes",
                   static_cast<const void*>(zone), new_size);
        log::flush();
        fflush(nullptr);
        abort();
    }
    if (iszero) {  // an empty zone is replaced rather than chained
        zone->memory = newzone->memory;
        free(newzone);
    } else {  // newzone takes over the old block; the fresh block becomes active
        void* fresh = newzone->memory;
        newzone->memories = zone->memories;
        newzone->memory = zone->memory;
        newzone->size = zone->size;
        zone->memory = fresh;
        zone->memories = newzone;
    }
    zone->size = new_size;
    zone->offset = 0;
}

}  // namespace

EXPORT void* llvm_zone_malloc(llvm_zone_t* zone, uint64_t size) {
    if constexpr (DEBUG_ZONE_ALLOC) {
        log::trace(log::zone, "allocating {} bytes in zone {:p}: memory {:p}, offset {}, size {}",
                   size, static_cast<const void*>(zone), static_cast<const void*>(zone->memory),
                   zone->offset, zone->size);
    }
    const uint64_t footprint = zone_footprint(size);
    if (zone->offset + footprint >= zone->size) [[unlikely]] {
        zone_extend(zone, footprint);
    }
    auto block = reinterpret_cast<char*>(zone->memory) + zone->offset;
    ZONE_UNPOISON(block, size_t(footprint));
    memset(block, 0, size_t(footprint));
    auto newptr = block + LLVM_ZONE_ALIGN;  // skip past size header
    *(reinterpret_cast<uint64_t*>(newptr) - 1) = size;
    ZONE_POISON(block, LLVM_ZONE_ALIGN - sizeof(uint64_t));
    ZONE_POISON(newptr + size, size_t(footprint - LLVM_ZONE_ALIGN - size));
    zone->offset += footprint;
    return newptr;
}

llvm_zone_stack* llvm_threads_get_zone_stack() {
    return tls_llvm_zone_stack;
}

void llvm_threads_set_zone_stack(llvm_zone_stack* Stack) {
    tls_llvm_zone_stack = Stack;
}

void llvm_push_zone_stack(llvm_zone_t* Zone) {
    auto stack(reinterpret_cast<llvm_zone_stack*>(malloc(sizeof(llvm_zone_stack))));
    stack->head = Zone;
    stack->tail = llvm_threads_get_zone_stack();
    llvm_threads_set_zone_stack(stack);
}

llvm_zone_t* llvm_peek_zone_stack() {
    llvm_zone_stack* stack = llvm_threads_get_zone_stack();
    if (!stack) [[unlikely]] {  // for the moment create a "DEFAULT" zone if stack is nullptr
        if constexpr (DEBUG_ZONE_STACK) {
            log::trace(log::zone, "peeking at a null zone stack");
        }
        llvm_zone_t* z = llvm_zone_create(uint64_t{1024} * 1024);  // default root zone is 1M
        llvm_push_zone_stack(z);
        if constexpr (DEBUG_ZONE_STACK) {
            log::trace(log::zone, "created a 1M default zone {:p} ({} bytes) on zone stack {:p}",
                       static_cast<const void*>(z), z->size,
                       static_cast<const void*>(llvm_threads_get_zone_stack()));
        }
        return z;
    }
    llvm_zone_t* z = stack->head;
    if constexpr (DEBUG_ZONE_STACK) {
        log::trace(log::zone, "zone stack {:p}: peeking at zone {:p} ({} bytes)",
                   static_cast<const void*>(stack), static_cast<const void*>(z), z->size);
    }
    return z;
}

EXPORT llvm_zone_t* llvm_pop_zone_stack() {
    auto stack(llvm_threads_get_zone_stack());
    if (!stack) [[unlikely]] {
        if constexpr (DEBUG_ZONE_STACK) {
            log::trace(log::zone, "popping from an empty zone stack");
        }
        return nullptr;
    }
    llvm_zone_t* head = stack->head;
    llvm_zone_stack* tail = stack->tail;
    if constexpr (DEBUG_ZONE_STACK) {
        if (!tail) {
            log::trace(log::zone, "zone stack {:p}: popping zone {:p} ({} bytes), stack now empty",
                       static_cast<const void*>(stack), static_cast<const void*>(head), head->size);
        } else {
            log::trace(log::zone,
                       "zone stack {:p}: popping zone {:p} ({} bytes) back to zone {:p} ({} bytes)",
                       static_cast<const void*>(stack), static_cast<const void*>(head), head->size,
                       static_cast<const void*>(tail->head), tail->head->size);
        }
    }
    free(stack);
    llvm_threads_set_zone_stack(tail);
    return head;
}

EXPORT void llvm_zone_print(llvm_zone_t* zone) {
    auto tmp(zone);
    auto total_size(zone->size);
    int64_t segments(1);
    while (tmp->memories) {
        tmp = tmp->memories;
        total_size += tmp->size;
        segments++;
    }
    printf("<MemZone(%p) size(%" PRIu64 ") free(%" PRIu64 ") segs(%" PRId64 ")>",
           static_cast<void*>(zone), total_size, (zone->size - zone->offset), segments);
}

EXPORT uint64_t llvm_zone_ptr_size(void* ptr)  // could be inline version in llvm (as well)
{
    return *(reinterpret_cast<uint64_t*>(ptr) - 1);
}

// Returns true on failure (generated code treats a non-zero result as an
// error, see llvm_runtime_error in EXTLLVM.cpp).
EXPORT bool llvm_zone_copy_ptr(void* ptr1, void* ptr2) {
    const uint64_t size1 = llvm_zone_ptr_size(ptr1);
    const uint64_t size2 = llvm_zone_ptr_size(ptr2);
    if (size1 != size2 || !size1) [[unlikely]] {
        return true;
    }
    std::memcpy(ptr2, ptr1, size_t(size1));
    return false;
}

EXPORT bool llvm_ptr_in_zone(llvm_zone_t* zone, void* ptr) {
    while (zone &&
           (ptr < zone->memory || ptr >= reinterpret_cast<char*>(zone->memory) + zone->size)) {
        zone = zone->memories;
    }
    return zone != nullptr;
}

EXPORT void* llvm_zone_malloc_from_current_zone(uint64_t size) {
    return llvm_zone_malloc(llvm_peek_zone_stack(), size);
}

EXPORT bool llvm_ptr_in_current_zone(void* ptr) {
    return llvm_ptr_in_zone(llvm_peek_zone_stack(), ptr);
}

EXPORT llvm_zone_t* llvm_peek_zone_stack_extern() {
    return llvm_peek_zone_stack();
}

EXPORT void llvm_push_zone_stack_extern(llvm_zone_t* Zone) {
    llvm_push_zone_stack(Zone);
}

EXPORT llvm_zone_t* llvm_zone_create_extern(uint64_t Size) {
    return llvm_zone_create(Size);
}

namespace {

thread_local llvm_zone_t* tls_llvm_callback_zone = nullptr;

inline llvm_zone_t* llvm_threads_get_callback_zone() {
    if (!tls_llvm_callback_zone) [[unlikely]] {
        tls_llvm_callback_zone =
            llvm_zone_create(uint64_t{1024} * 1024);  // default callback zone 1M
    }
    return tls_llvm_callback_zone;
}

}  // namespace

EXPORT llvm_zone_t* llvm_zone_callback_setup() {
    auto zone(llvm_threads_get_callback_zone());
    llvm_push_zone_stack(zone);
    return llvm_zone_reset(zone);
}

SetAside::SetAside(llvm_zone_stack*& Base) : mBase(Base), mTop(llvm_threads_get_zone_stack()) {
    for (llvm_zone_stack* zone = mTop; zone != mBase; zone = zone->tail) {
        if (!zone) {  // Base has been popped, so none of these were pushed since
            mLowest = nullptr;
            mBase = mTop;
            break;
        }
        mLowest = zone;
    }
    llvm_threads_set_zone_stack(mBase);
}

SetAside::~SetAside() {
    mBase = llvm_threads_get_zone_stack();
    if (mLowest) {
        mLowest->tail = mBase;
        llvm_threads_set_zone_stack(mTop);
    }
}

}  // namespace extemp::zones
