#include <gtest/gtest.h>

#include <cstdint>
#include <cstring>
#include <vector>

#include "EXTZones.h"

using extemp::zones::llvm_ptr_in_zone;
using extemp::zones::llvm_zone_copy_ptr;
using extemp::zones::llvm_zone_create;
using extemp::zones::llvm_zone_destroy;
using extemp::zones::llvm_zone_malloc;
using extemp::zones::llvm_zone_ptr_size;

namespace {

struct Zone {
    llvm_zone_t* z;
    explicit Zone(uint64_t size) : z(llvm_zone_create(size)) {}
    ~Zone() {
        llvm_zone_destroy(z);
    }
    char* base() const {
        return static_cast<char*>(z->memory);
    }
};

// Footprint of an allocation as the allocator lays it out: a 32-byte size
// header plus the payload, the whole rounded up to a multiple of 32.
uint64_t footprint(uint64_t size) {
    return (size + LLVM_ZONE_ALIGN + LLVM_ZONE_ALIGNPAD) & ~LLVM_ZONE_ALIGNPAD;
}

}  // namespace

TEST(Zones, AllocationThatFitsStaysInsideTheZone) {
    Zone zone(1000);
    char* old_memory = zone.base();
    // 960 + 32 header = 992, already a multiple of 32: the largest request that
    // fits in a 1000-byte zone.
    auto* p = static_cast<char*>(llvm_zone_malloc(zone.z, 960));
    ASSERT_NE(p, nullptr);
    EXPECT_EQ(zone.z->memory, old_memory) << "no extension expected";
    EXPECT_EQ(zone.z->memories, nullptr);
    EXPECT_GE(p, old_memory + LLVM_ZONE_ALIGN);
    EXPECT_LE(p + 960, old_memory + 1000);
    EXPECT_EQ(llvm_zone_ptr_size(p), 960u);
    EXPECT_EQ(zone.z->offset, footprint(960));
    EXPECT_TRUE(llvm_ptr_in_zone(zone.z, p));
}

TEST(Zones, RoundedFootprintIsCheckedNotTheRawSize) {
    // 961 bytes needs 961 + 32 = 993 < 1000 unrounded, but rounds up to 1024.
    // Checking the unrounded size let the memset run 24 bytes past the end;
    // the rounded footprint must go to the extension path instead.
    Zone zone(1000);
    char* old_memory = zone.base();
    auto* p = static_cast<char*>(llvm_zone_malloc(zone.z, 961));
    ASSERT_NE(p, nullptr);
    ASSERT_NE(zone.z->memories, nullptr) << "961 bytes must extend a 1000-byte zone";
    EXPECT_NE(zone.z->memory, old_memory);
    EXPECT_EQ(zone.z->memories->memory, old_memory) << "old block is kept on the chain";
    EXPECT_EQ(zone.z->memories->size, 1000u);
    EXPECT_EQ(zone.z->size, 2048u) << "max(1000, 1024) doubled";
    EXPECT_EQ(zone.z->offset, footprint(961));
    EXPECT_GE(p, zone.base() + LLVM_ZONE_ALIGN);
    EXPECT_LE(p + 961, zone.base() + zone.z->size);
    EXPECT_EQ(llvm_zone_ptr_size(p), 961u);
}

TEST(Zones, PointersFromEarlierBlocksRemainValidAfterExtension) {
    Zone zone(1000);
    auto* first = static_cast<char*>(llvm_zone_malloc(zone.z, 100));
    std::memset(first, 0x5a, 100);
    auto* second = static_cast<char*>(llvm_zone_malloc(zone.z, 4000));
    ASSERT_NE(zone.z->memories, nullptr);
    EXPECT_TRUE(llvm_ptr_in_zone(zone.z, first));
    EXPECT_TRUE(llvm_ptr_in_zone(zone.z, second));
    for (int i = 0; i < 100; ++i) {
        EXPECT_EQ(first[i], 0x5a);
    }
    for (int i = 0; i < 4000; ++i) {
        ASSERT_EQ(second[i], 0) << "fresh allocations are zeroed";
    }
    int on_stack = 0;
    EXPECT_FALSE(llvm_ptr_in_zone(zone.z, &on_stack));
}

TEST(Zones, EmptyZoneIsReplacedRatherThanChained) {
    Zone zone(0);
    EXPECT_EQ(zone.z->memory, nullptr);
    auto* p = llvm_zone_malloc(zone.z, 10);
    ASSERT_NE(p, nullptr);
    EXPECT_EQ(zone.z->memories, nullptr);
    EXPECT_EQ(zone.z->size, 1024u);
    EXPECT_TRUE(llvm_ptr_in_zone(zone.z, p));
}

TEST(Zones, CopyPtrCopiesThePayloadAndNothingAfterIt) {
    Zone zone(4096);
    auto* src = static_cast<char*>(llvm_zone_malloc(zone.z, 10));
    auto* dst = static_cast<char*>(llvm_zone_malloc(zone.z, 10));
    auto* after = static_cast<char*>(llvm_zone_malloc(zone.z, 40));
    std::memset(src, 0x5a, 10);
    std::memset(after, 0x77, 40);
    EXPECT_FALSE(llvm_zone_copy_ptr(src, dst)) << "equal sizes copy";
    for (int i = 0; i < 10; ++i) {
        EXPECT_EQ(dst[i], 0x5a);
    }
    EXPECT_EQ(llvm_zone_ptr_size(after), 40u) << "the next allocation's header is untouched";
    for (int i = 0; i < 40; ++i) {
        EXPECT_EQ(after[i], 0x77) << "the next allocation is untouched";
    }
    auto* other = static_cast<char*>(llvm_zone_malloc(zone.z, 11));
    EXPECT_TRUE(llvm_zone_copy_ptr(src, other)) << "different sizes refuse";
}

TEST(Zones, RequestTooLargeToRepresentAborts) {
    Zone zone(1000);
    EXPECT_DEATH(llvm_zone_malloc(zone.z, UINT64_MAX - 8), "not representable");
}

namespace {

// This thread's zones, from the top of the stack down.
std::vector<llvm_zone_t*> zones() {
    std::vector<llvm_zone_t*> found;
    for (auto* s = extemp::zones::llvm_threads_get_zone_stack(); s; s = s->tail) {
        found.push_back(s->head);
    }
    return found;
}

// A zone stack for one test: a root zone and three more.
class ZoneStack : public ::testing::Test {
  protected:
    using Stack = std::vector<llvm_zone_t*>;
    Zone root{0}, a{0}, b{0}, c{0};
    llvm_zone_stack* before = extemp::zones::llvm_threads_get_zone_stack();

    void SetUp() override {
        extemp::zones::llvm_threads_set_zone_stack(nullptr);
    }
    void TearDown() override {
        while (extemp::zones::llvm_pop_zone_stack()) {
        }
        extemp::zones::llvm_threads_set_zone_stack(before);
    }
    static void push(const Zone& Z) {
        extemp::zones::llvm_push_zone_stack(Z.z);
    }
    static llvm_zone_t* pop() {
        return extemp::zones::llvm_pop_zone_stack();
    }
    static llvm_zone_stack* top() {
        return extemp::zones::llvm_threads_get_zone_stack();
    }
};
using ZonesSetAside = ZoneStack;

}  // namespace

TEST_F(ZoneStack, UnwindsToTheBase) {
    push(root);
    push(a);
    const llvm_zone_stack* base = top();
    extemp::zones::llvm_threads_unwind_zone_stack(base);
    EXPECT_EQ(zones(), (Stack{a.z, root.z}));
    push(b);
    push(c);
    extemp::zones::llvm_threads_unwind_zone_stack(base);
    EXPECT_EQ(zones(), (Stack{a.z, root.z}));
    EXPECT_NE(llvm_zone_malloc(b.z, 8), nullptr);  // it is still there
    pop();
    extemp::zones::llvm_threads_unwind_zone_stack(base);  // which has been popped
    EXPECT_EQ(zones(), (Stack{root.z}));
    extemp::zones::llvm_threads_unwind_zone_stack(nullptr);
    EXPECT_EQ(zones(), Stack{});
}

TEST_F(ZonesSetAside, TheOnesPushedSinceAreOutOfTheWay) {
    push(root);
    llvm_zone_stack* base = top();
    push(a);
    push(b);
    {
        const extemp::zones::SetAside aside(base);
        EXPECT_EQ(zones(), (Stack{root.z}));
        push(c);
        EXPECT_EQ(pop(), c.z);
    }
    EXPECT_EQ(zones(), (Stack{b.z, a.z, root.z}));
    EXPECT_EQ(base->head, root.z);
}

TEST_F(ZonesSetAside, WithNoneSince) {
    push(root);
    llvm_zone_stack* base = top();
    {
        const extemp::zones::SetAside aside(base);
        EXPECT_EQ(zones(), (Stack{root.z}));
        push(a);
    }
    EXPECT_EQ(zones(), (Stack{a.z, root.z}));
    EXPECT_EQ(base, top());
}

TEST_F(ZonesSetAside, WithNoneAtTheBase) {
    llvm_zone_stack* base = nullptr;
    push(a);
    {
        const extemp::zones::SetAside aside(base);
        EXPECT_EQ(zones(), Stack{});
        push(root);
    }
    EXPECT_EQ(zones(), (Stack{a.z, root.z}));
}

// A zone which the code in the middle leaves behind goes beneath the ones
// which were set aside, and stays there the next time.
TEST_F(ZonesSetAside, OneLeftBehindGoesBeneath) {
    push(root);
    llvm_zone_stack* base = top();
    push(a);
    {
        const extemp::zones::SetAside aside(base);
        push(b);
    }
    EXPECT_EQ(zones(), (Stack{a.z, b.z, root.z}));
    {
        const extemp::zones::SetAside aside(base);
        EXPECT_EQ(zones(), (Stack{b.z, root.z}));
        EXPECT_EQ(pop(), b.z);
    }
    EXPECT_EQ(zones(), (Stack{a.z, root.z}));
}

// The task has popped a zone which was there when it began.
TEST_F(ZonesSetAside, WhenTheBaseHasGone) {
    push(root);
    push(a);
    llvm_zone_stack* base = top();
    pop();
    push(b);
    {
        const extemp::zones::SetAside aside(base);
        EXPECT_EQ(zones(), (Stack{b.z, root.z}));
    }
    EXPECT_EQ(zones(), (Stack{b.z, root.z}));
    EXPECT_EQ(base, top());
}
