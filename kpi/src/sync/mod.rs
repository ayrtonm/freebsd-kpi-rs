/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2024 Ayrton Muñoz
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY THE AUTHOR AND CONTRIBUTORS ``AS IS'' AND
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE AUTHOR OR CONTRIBUTORS BE LIABLE
 * FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 * DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
 * OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
 * HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
 * LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
 * OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
 * SUCH DAMAGE.
 */

use crate::bindings;
use core::any::type_name;
use core::cell::UnsafeCell;
use core::fmt;
use core::fmt::{Debug, Formatter};
use core::marker::PhantomData;
use core::mem::MaybeUninit;
use core::ops::{Deref, DerefMut};
use core::pin::Pin;
use core::sync::atomic::{AtomicBool, AtomicU8, Ordering};

/// Rust-style atomic reference counting with memory backed malloc(9)
pub mod arc;
/// Mutex and SpinLock backed by mtx(9)
pub mod mtx;
/// Shared/Exclusive lock backed by sx(9)
pub mod sx;

const ONCE_INIT_UNINIT: u8 = 0;
const ONCE_INIT_RUNNING: u8 = 1;
const ONCE_INIT_COMPLETE: u8 = 2;

#[derive(Debug)]
pub struct OnceInit<T> {
    t: UnsafeCell<MaybeUninit<T>>,
    state: AtomicU8,
}

impl<T> Default for OnceInit<T> {
    fn default() -> Self {
        Self::uninit()
    }
}

impl<T> OnceInit<T> {
    pub fn uninit() -> Self {
        Self {
            t: UnsafeCell::new(MaybeUninit::uninit()),
            state: AtomicU8::new(ONCE_INIT_UNINIT),
        }
    }

    pub fn new(t: T) -> Self {
        Self {
            t: UnsafeCell::new(MaybeUninit::new(t)),
            state: AtomicU8::new(ONCE_INIT_COMPLETE),
        }
    }

    pub fn init(&self, t: T) -> &T {
        // Claim exclusive right to write `t`. This alone doesn't need to publish anything to
        // readers yet, since the state isn't COMPLETE until after the write below.
        if self
            .state
            .compare_exchange(
                ONCE_INIT_UNINIT,
                ONCE_INIT_RUNNING,
                Ordering::Relaxed,
                Ordering::Relaxed,
            )
            .is_err()
        {
            panic!("already init {:?}", type_name::<T>());
        }
        let r = &*unsafe { self.t.get().as_mut().unwrap().write(t) };
        // Release-pairs with the Acquire load in try_get() so the write above is visible to any
        // thread that observes COMPLETE.
        self.state.store(ONCE_INIT_COMPLETE, Ordering::Release);
        r
    }

    pub fn get(&self) -> &T {
        self.try_get().unwrap()
    }

    pub fn try_get(&self) -> Option<&T> {
        if self.state.load(Ordering::Acquire) != ONCE_INIT_COMPLETE {
            None
        } else {
            Some(unsafe { self.t.get().as_ref().unwrap().assume_init_ref() })
        }
    }

    pub fn is_init(&self) -> bool {
        self.state.load(Ordering::Relaxed) == ONCE_INIT_COMPLETE
    }

    pub fn get_mut(&mut self) -> &mut T {
        assert!(*self.state.get_mut() == ONCE_INIT_COMPLETE);
        unsafe { self.t.get_mut().assume_init_mut() }
    }

    pub fn get_pin(self: Pin<&Self>) -> Pin<&T> {
        unsafe { self.map_unchecked(|t| t.get()) }
    }
}

impl<T> Drop for OnceInit<T> {
    fn drop(&mut self) {
        if *self.state.get_mut() == ONCE_INIT_COMPLETE {
            unsafe { self.t.get_mut().assume_init_drop() };
        }
    }
}

unsafe impl<T: Sync + Send> Sync for OnceInit<T> {}
unsafe impl<T: Send> Send for OnceInit<T> {}

// TODO: document that this is for safe mutable access i.e. not Unchecked
pub trait Mutable<T> {
    type Guard<'a>: DerefMut<Target = T>
    where
        Self: 'a;

    fn data_ptr(&self) -> *mut T;
    fn get_mut(&self) -> Self::Guard<'_>;
}

impl<T> Mutable<T> for Checked<T> {
    type Guard<'a>
        = CheckedGuard<'a, T>
    where
        T: 'a;

    fn data_ptr(&self) -> *mut T {
        Checked::as_ptr(self)
    }

    fn get_mut(&self) -> Self::Guard<'_> {
        Checked::get_mut(self)
    }
}

/// A value borrow-checked at runtime
///
/// This is intended for variables which are shared between multiple threads but which are expected
/// to only be accessed by one thread at a time. Attempting to access the `T` from multiple threads
/// at the same will make it panic. Note that this is essentially a mutex that doesn't sleep since
/// it uses a single atomic flag to ensure exclusive access and does not differentiate between
/// readers and writers. It has the benefit of not using the existing `mtx(9)` machinery though
/// which should make it somewhat lower cost.
#[derive(Default)]
pub struct Checked<T> {
    t: UnsafeCell<T>,
    borrowed: AtomicBool,
}

impl<T: Debug> Debug for Checked<T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let mut res = f.debug_struct("Checked");
        if self
            .borrowed
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_ok()
        {
            let guard = CheckedGuard {
                value: self.t.get(),
                borrowed: &self.borrowed,
            };
            res.field("t", &*guard);
        } else {
            res.field("t", &"<borrowed>");
        }
        res.finish()
    }
}

// Send for Checked<T> is automatically derived
unsafe impl<T: Send> Sync for Checked<T> {}

impl<T> Checked<T> {
    /// Creates a new `Checked<T>`
    pub const fn new(t: T) -> Self {
        Self {
            t: UnsafeCell::new(t),
            borrowed: AtomicBool::new(false),
        }
    }

    pub fn as_ptr(&self) -> *mut T {
        self.t.get()
    }

    /// Get mutable access to the `T`.
    ///
    /// This panics if the `Checked<T>` is already borrowed.
    pub fn get_mut(&self) -> CheckedGuard<'_, T> {
        if !self
            .borrowed
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_ok()
        {
            // TODO: Find a way to improve diagnostics. There are two problems: 1. this method
            // doesn't have `T: Debug` so it might not be possible to debug print its value w/o
            // specialization and 2. there's no good way to get the local variable name for the
            // given Checked<T>. It might be possible to fix the latter in debug builds by doing
            // something like parsing DWARF debug info when we get to this point but that's super
            // ugly. I'll have to live with just the type name for now.
            panic!("already borrowed {:?}", type_name::<T>());
        }
        CheckedGuard {
            value: self.t.get(),
            borrowed: &self.borrowed,
        }
    }
}

/// A reference to a mutably borrowed [`Checked<T>`]
pub struct CheckedGuard<'b, T: ?Sized> {
    value: *mut T,
    borrowed: &'b AtomicBool,
}

impl<'b, T: Debug> Debug for CheckedGuard<'b, T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        Debug::fmt(self.deref(), f)
    }
}

impl<T: ?Sized> Deref for CheckedGuard<'_, T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        unsafe { self.value.as_ref().unwrap() }
    }
}

impl<T: ?Sized> DerefMut for CheckedGuard<'_, T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.value.as_mut().unwrap() }
    }
}

impl<T: ?Sized> Drop for CheckedGuard<'_, T> {
    fn drop(&mut self) {
        self.borrowed.store(false, Ordering::Release);
    }
}

// CheckedGuard mostly matches MutexGuard, but because it doesn't go through the mtx KPI it can move between threads (impl Send)
unsafe impl<T: ?Sized + Send> Send for CheckedGuard<'_, T> {}
unsafe impl<T: ?Sized + Sync> Sync for CheckedGuard<'_, T> {}

#[derive(Default)]
pub struct Unchecked<T> {
    t: UnsafeCell<T>,
}

impl<T> Debug for Unchecked<T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        // Reading the contents would need the caller's guarantee of exclusive access
        f.debug_struct("Unchecked").finish_non_exhaustive()
    }
}

// All access to the contents goes through unsafe fns whose callers guarantee there are no
// conflicting accesses, so sharing an Unchecked<T> between threads is as safe as sending a T.
unsafe impl<T: Send> Sync for Unchecked<T> {}

impl<T> Unchecked<T> {
    pub const fn new(t: T) -> Self {
        Self {
            t: UnsafeCell::new(t),
        }
    }

    pub fn as_ptr(&self) -> *mut T {
        self.t.get()
    }

    // TODO: doesn't strictly need to be unsafe
    pub unsafe fn get(&self) -> &T {
        unsafe { self.t.get().as_ref().unwrap() }
    }

    pub unsafe fn get_mut(&self) -> &mut T {
        unsafe { self.t.get().as_mut().unwrap() }
    }
}

#[derive(Debug)]
pub(crate) struct RawSpinLock(AtomicBool);

// PhantomData makes it !Send so it gets unlocked on the same CPU
pub(crate) struct RawSpinLockGuard<'a>(&'a RawSpinLock, PhantomData<*const ()>);

impl RawSpinLock {
    pub const fn new() -> Self {
        Self(AtomicBool::new(false))
    }

    pub fn lock(&self) -> RawSpinLockGuard<'_> {
        unsafe { bindings::spinlock_enter() };
        while self
            .0
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            core::hint::spin_loop();
        }
        RawSpinLockGuard(self, PhantomData)
    }
}

impl Drop for RawSpinLockGuard<'_> {
    fn drop(&mut self) {
        self.0.0.store(false, Ordering::Release);
        unsafe { bindings::spinlock_exit() };
    }
}

#[cfg(test)]
mod tests {
    use crate::bindings::u_int;
    use crate::prelude::*;
    use crate::sync::arc::Arc;
    use core::sync::atomic::{AtomicU32, Ordering};

    #[unsafe(no_mangle)]
    fn rust_bindings_refcount_init(count: *mut u_int, value: u_int) {
        unsafe { AtomicU32::from_ptr(count).store(value, Ordering::Relaxed) }
    }

    #[unsafe(no_mangle)]
    fn rust_bindings_refcount_load(count: *mut u_int) -> u_int {
        unsafe { AtomicU32::from_ptr(count).load(Ordering::Relaxed) }
    }

    #[unsafe(no_mangle)]
    fn rust_bindings_refcount_acquire(count: *mut u_int) -> u_int {
        unsafe { AtomicU32::from_ptr(count).fetch_add(1, Ordering::Relaxed) }
    }

    #[unsafe(no_mangle)]
    fn rust_bindings_refcount_release(count: *mut u_int) -> bool {
        let old_val = unsafe { AtomicU32::from_ptr(count).fetch_sub(1, Ordering::Relaxed) };
        old_val == 1
    }

    #[test]
    fn arc() {
        let x = Arc::try_new(42u32, M_DEVBUF, M_NOWAIT).unwrap();
        assert_eq!(x.snapshot_refcount(), 1);
        {
            let y = x.clone();
            assert_eq!(y.snapshot_refcount(), 2);
            assert_eq!(x.snapshot_refcount(), 2);
        }
        assert_eq!(x.snapshot_refcount(), 1);
        let z = x.clone();
        assert_eq!(z.snapshot_refcount(), 2);
        assert_eq!(x.snapshot_refcount(), 2);
        drop(x);
        assert_eq!(z.snapshot_refcount(), 1);
    }
}
