//! The stack that the calls of one machine run on.
//!
//! Calls between contracts nest on the stack of the machine too, about 3 kB
//! each, and a thread of a static build has little: 128 kB with musl. The
//! memory is taken once and every call uses it again. A new stack for each
//! call cost three system calls, and giving it back stopped all cores for a
//! moment.

/// Enough for 1024 nested calls.
const SIZE: usize = 16 << 20;

#[cfg(unix)]
pub struct Stack {
    low: *mut u8,
    page: usize,
}

// One thread at a time uses a machine, and with it the stack.
#[cfg(unix)]
unsafe impl Send for Stack {}

#[cfg(unix)]
impl Stack {
    pub fn new() -> Self {
        unsafe {
            let page = libc::sysconf(libc::_SC_PAGESIZE) as usize;
            let low = libc::mmap(std::ptr::null_mut(), page + SIZE, libc::PROT_NONE, libc::MAP_PRIVATE | libc::MAP_ANON, -1, 0);
            assert!(low != libc::MAP_FAILED, "evm2: no memory for a stack");
            // The lowest page stays closed: a stack that grows past its end
            // stops the process and does not write over other memory.
            let open = libc::mprotect(low.add(page), SIZE, libc::PROT_READ | libc::PROT_WRITE);
            assert!(open == 0, "evm2: no memory for a stack");
            Self { low: low.cast(), page }
        }
    }

    /// Runs `f` on this stack. A panic in it goes on in the caller.
    pub fn run<R>(&mut self, f: impl FnOnce() -> R) -> R {
        use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
        // No panic may pass through the change of stacks, so it is carried over as a value.
        let result = unsafe { psm::on_stack(self.low.add(self.page), SIZE, || catch_unwind(AssertUnwindSafe(f))) };
        result.unwrap_or_else(|panic| resume_unwind(panic))
    }
}

#[cfg(unix)]
impl Drop for Stack {
    fn drop(&mut self) {
        unsafe { libc::munmap(self.low.cast(), self.page + SIZE) };
    }
}

/// Elsewhere every call gets a new stack.
#[cfg(not(unix))]
pub struct Stack;

#[cfg(not(unix))]
impl Stack {
    pub fn new() -> Self {
        Self
    }

    pub fn run<R>(&mut self, f: impl FnOnce() -> R) -> R {
        stacker::grow(SIZE, f)
    }
}
