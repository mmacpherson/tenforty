use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

#[derive(Clone, Copy, Default, serde::Serialize)]
pub(crate) struct AllocationTally {
    pub calls: usize,
    pub requested_bytes: usize,
}

thread_local! {
    static ALLOCATIONS: Cell<Option<AllocationTally>> = const { Cell::new(None) };
}

struct TrackingAllocator;

#[global_allocator]
static ALLOCATOR: TrackingAllocator = TrackingAllocator;

fn count_allocation(bytes: usize) {
    let _ = ALLOCATIONS.try_with(|count| {
        if let Some(previous) = count.get() {
            count.set(Some(AllocationTally {
                calls: previous.calls.saturating_add(1),
                requested_bytes: previous.requested_bytes.saturating_add(bytes),
            }));
        }
    });
}

// The counter is thread-local and uses no heap. System still performs
// the original allocation, resize and deallocation for every caller.
unsafe impl GlobalAlloc for TrackingAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        count_allocation(layout.size());
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        count_allocation(size);
        unsafe { System.realloc(ptr, layout, size) }
    }
}

pub(crate) fn measure<T>(run: impl FnOnce() -> T) -> (T, AllocationTally) {
    struct Reset;
    impl Drop for Reset {
        fn drop(&mut self) {
            ALLOCATIONS.set(None);
        }
    }
    let _reset = Reset;
    assert!(ALLOCATIONS
        .replace(Some(AllocationTally::default()))
        .is_none());
    let result = run();
    (result, ALLOCATIONS.get().unwrap())
}
