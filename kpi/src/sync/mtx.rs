/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2025 Ayrton Muñoz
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

use crate::ErrCode;
use crate::bindings::{MTX_DEF, MTX_SPIN, MTX_UNOWNED, mtx};
use crate::intr::Channel;
use crate::prelude::*;
use crate::sync::Mutable;
use core::cell::UnsafeCell;
use core::ffi::{CStr, c_int};
use core::marker::{PhantomData, PhantomPinned};
use core::mem::{MaybeUninit, drop};
use core::ops::{Deref, DerefMut};
use core::pin::Pin;
use core::ptr::null_mut;
use core::sync::atomic::{AtomicU64, Ordering};

pub struct MutexGuard<'a, T> {
    lock: &'a Mutex<T>,
    // Alternative to `impl !Send for MutexGuard {}`
    _marker: PhantomData<*const ()>,
}

// TODO: Replace _marker field with this once negative_impls are stable
//impl<'a, T> !Send for MutexGuard<'a, T> {}
unsafe impl<'a, T: Sync> Sync for MutexGuard<'a, T> {}

impl<T> Deref for MutexGuard<'_, T> {
    type Target = T;

    fn deref(&self) -> &T {
        unsafe { self.lock.data.get().as_ref().unwrap() }
    }
}

impl<T> DerefMut for MutexGuard<'_, T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.lock.data.get().as_mut().unwrap() }
    }
}

impl<T> Mutable<T> for Mutex<T> {
    type Guard<'a>
        = MutexGuard<'a, T>
    where
        T: 'a;

    fn data_ptr(&self) -> *mut T {
        self.data.get()
    }

    fn get_mut(&self) -> Self::Guard<'_> {
        mtx_lock(self)
    }
}

pub struct SpinLockGuard<'a, T> {
    lock: &'a SpinLock<T>,
    // Alternative to `impl !Send for SpinLockGuard {}`
    _marker: PhantomData<*const ()>,
}

// TODO: Replace _marker field with this once negative_impls are stable
//impl<'a, T> !Send for SpinLockGuard<'a, T> {}
unsafe impl<'a, T: Sync> Sync for SpinLockGuard<'a, T> {}

impl<T> Deref for SpinLockGuard<'_, T> {
    type Target = T;

    fn deref(&self) -> &T {
        unsafe { self.lock.data.get().as_ref().unwrap() }
    }
}

impl<T> DerefMut for SpinLockGuard<'_, T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.lock.data.get().as_mut().unwrap() }
    }
}

impl<T> Mutable<T> for SpinLock<T> {
    type Guard<'a>
        = SpinLockGuard<'a, T>
    where
        T: 'a;

    fn data_ptr(&self) -> *mut T {
        self.data.get()
    }

    fn get_mut(&self) -> Self::Guard<'_> {
        mtx_lock_spin(self)
    }
}

#[doc(hidden)]
#[derive(Debug, Default)]
pub struct MtxCommon {
    inner: UnsafeCell<mtx>,
}

impl MtxCommon {
    pub const fn new() -> Self {
        let m: mtx = unsafe { MaybeUninit::zeroed().assume_init() };
        let inner = UnsafeCell::new(m);
        Self { inner }
    }
}

unsafe impl<T: Send> Send for Mutex<T> {}
unsafe impl<T: Send> Sync for Mutex<T> {}

unsafe impl<T: Send> Send for SpinLock<T> {}
unsafe impl<T: Send> Sync for SpinLock<T> {}

#[derive(Debug, Default)]
pub struct Mutex<T> {
    mtx_impl: MtxCommon,
    data: UnsafeCell<T>,
    _marker: PhantomPinned,
}

impl<T> Mutex<T> {
    pub const fn new(t: T) -> Self {
        let mtx_impl = MtxCommon::new();
        Self {
            mtx_impl,
            data: UnsafeCell::new(t),
            _marker: PhantomPinned,
        }
    }

    pub fn data_ptr(&self) -> *mut T {
        self.data.get()
    }

    pub fn get_mut(&mut self) -> &mut T {
        unsafe { self.data_ptr().as_mut().unwrap() }
    }
}

#[derive(Debug, Default)]
pub struct SpinLock<T> {
    mtx_impl: MtxCommon,
    data: UnsafeCell<T>,
    _marker: PhantomPinned,
}

impl<T> SpinLock<T> {
    pub const fn new(t: T) -> Self {
        let mtx_impl = MtxCommon::new();
        Self {
            mtx_impl,
            data: UnsafeCell::new(t),
            _marker: PhantomPinned,
        }
    }

    pub fn data_ptr(&self) -> *mut T {
        self.data.get()
    }
}

pub trait Lockable {
    const SPINS: bool;
    #[doc(hidden)]
    fn get_impl_mut(&self) -> &MtxCommon;
}

impl<T> Lockable for Mutex<T> {
    const SPINS: bool = false;
    fn get_impl_mut(&self) -> &MtxCommon {
        &self.mtx_impl
    }
}

impl<T> Lockable for SpinLock<T> {
    const SPINS: bool = true;
    fn get_impl_mut(&self) -> &MtxCommon {
        &self.mtx_impl
    }
}

#[repr(C)]
#[derive(Copy, Clone, Debug, Default, PartialEq, Eq)]
pub struct MtxFlags(pub(crate) c_int);

gen_bitflag_ops!(MtxFlags);

#[doc(inline)]
pub use wrappers::*;

#[doc(hidden)]
pub mod wrappers {
    use super::*;

    gen_newtype! {
        MtxFlags as i32,
        // Intentionally not supported
        //MTX_RECURSE,
        MTX_QUIET,
        MTX_NOWITNESS,
        MTX_DUPOK,
        MTX_NOPROFILE,
        MTX_NEW,
    }

    pub fn mtx_init<M: Lockable>(
        lock: Pin<&M>,
        name: &'static CStr,
        kind: Option<&'static CStr>,
        flags: Option<MtxFlags>,
    ) {
        let name_ptr = name.as_ptr();
        let kind_ptr = match kind {
            Some(k) => k.as_ptr(),
            None => null_mut(),
        };
        let variant = if M::SPINS { MTX_SPIN } else { MTX_DEF };
        let flags = match flags {
            Some(flags) => {
                assert!(!flags.contains(MtxFlags(bindings::MTX_RECURSE)));
                flags.0
            }
            None => 0,
        };
        let mtx_impl = lock.get_impl_mut();
        let mtx_ptr = mtx_impl.inner.get();
        unsafe {
            bindings::fn_mtx_init(mtx_ptr, name_ptr, kind_ptr, variant | flags);
        }
    }

    pub fn mtx_lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
        let mtx_impl = &mutex.mtx_impl;

        let mtx_ptr = mtx_impl.inner.get();
        unsafe {
            // Allowing recursive mutex would let you create multiple &mut T to the same thing
            // Omitting MTX_RECURSE doesn't do anything without INVARIANTS/WITNESS so let's enforce
            // it like this
            if bindings::fn_mtx_owned(mtx_ptr) != 0 {
                panic!("mtx_lock called again on mutex held by current thread");
            }
            bindings::fn_mtx_lock(mtx_ptr);
        };
        MutexGuard {
            lock: mutex,
            _marker: PhantomData,
        }
    }
    pub fn mtx_lock_spin<T>(mutex: &SpinLock<T>) -> SpinLockGuard<'_, T> {
        let mtx_impl = &mutex.mtx_impl;

        let mtx_ptr = mtx_impl.inner.get();
        unsafe {
            // Allowing recursive mutex would let you create multiple &mut T to the same thing
            // Omitting MTX_RECURSE doesn't do anything without INVARIANTS/WITNESS so let's enforce
            // it like this
            if bindings::fn_mtx_owned(mtx_ptr) != 0 {
                panic!("mtx_lock_spin called again on mutex held by current thread");
            }
            bindings::fn_mtx_lock_spin(mtx_ptr);
        };
        SpinLockGuard {
            lock: mutex,
            _marker: PhantomData,
        }
    }

    pub fn mtx_sleep<'a, T>(
        chan: &Channel,
        guard: MutexGuard<'a, T>,
        pri: c_int,
        wmesg: &CStr,
        timo: i32,
    ) -> (MutexGuard<'a, T>, Result<()>) {
        let lock = guard.lock;
        let mtx_ptr = lock.mtx_impl.inner.get();
        let lock_obj_ptr = unsafe { &raw mut (*mtx_ptr).lock_object };

        core::mem::forget(guard);

        let res = unsafe {
            bindings::_sleep(
                chan.get_ptr(),
                lock_obj_ptr,
                pri,
                wmesg.as_ptr(),
                bindings::tick_sbt * timo as i64,
                0,
                bindings::C_HARDCLOCK,
            )
        };

        let new_guard = MutexGuard {
            lock,
            _marker: PhantomData,
        };

        let result = if res != 0 {
            Err(ErrCode::from(res))
        } else {
            Ok(())
        };

        (new_guard, result)
    }

    pub fn mtx_sleep_spin<'a, T>(
        chan: &Channel,
        guard: SpinLockGuard<'a, T>,
        wmesg: &CStr,
        timo: i32,
    ) -> (SpinLockGuard<'a, T>, Result<()>) {
        let lock = guard.lock;
        let mtx_ptr = lock.mtx_impl.inner.get();

        core::mem::forget(guard);

        let res = unsafe {
            bindings::msleep_spin_sbt(
                chan.get_ptr(),
                mtx_ptr,
                wmesg.as_ptr(),
                bindings::tick_sbt * timo as i64,
                0,
                bindings::C_HARDCLOCK,
            )
        };

        let new_guard = SpinLockGuard {
            lock,
            _marker: PhantomData,
        };

        let result = if res != 0 {
            Err(ErrCode::from(res))
        } else {
            Ok(())
        };

        (new_guard, result)
    }

    pub fn mtx_unlock<T>(guard: MutexGuard<T>) {
        drop(guard)
    }

    pub fn mtx_unlock_spin<T>(guard: SpinLockGuard<T>) {
        drop(guard)
    }
}

impl Drop for MtxCommon {
    fn drop(&mut self) {
        let mtx_ptr = self.inner.get();
        let was_init = unsafe { bindings::fn_mtx_initialized(mtx_ptr) != 0 };
        if !was_init {
            return;
        }
        let mtx_lock_ptr = unsafe { &raw mut (*mtx_ptr).mtx_lock };
        let mtx_lock = unsafe { AtomicU64::from_ptr(mtx_lock_ptr) };
        let val = mtx_lock.load(Ordering::Relaxed);
        if val != MTX_UNOWNED as u64 {
            let owned_by_curthread = unsafe { bindings::fn_mtx_owned(mtx_ptr) != 0 };
            if !owned_by_curthread {
                panic!("tried to destroy a mutex held by another thread");
            }
        }
        unsafe { bindings::fn_mtx_destroy(mtx_ptr) }
    }
}

impl<T> Drop for MutexGuard<'_, T> {
    fn drop(&mut self) {
        let mtx_impl = &self.lock.mtx_impl;

        let mtx_ptr = mtx_impl.inner.get();
        unsafe {
            bindings::fn_mtx_unlock(mtx_ptr);
        };
    }
}

impl<T> Drop for SpinLockGuard<'_, T> {
    fn drop(&mut self) {
        let mtx_impl = &self.lock.mtx_impl;

        let mtx_ptr = mtx_impl.inner.get();
        unsafe {
            bindings::fn_mtx_unlock_spin(mtx_ptr);
        };
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::boxed::Box;

    #[test]
    fn basic_mutex() {
        let lock = Box::pin(Mutex::new(4u32));
        mtx_init(lock.as_ref(), c"", None, None);
        let mut x = mtx_lock(&lock);
        *x += 1;
        mtx_unlock(x);
    }

    #[test]
    fn basic_spinlock() {
        let lock = Box::pin(SpinLock::new(4u32));
        mtx_init(lock.as_ref(), c"", None, None);
        let mut x = mtx_lock_spin(&lock);
        *x += 1;
        mtx_unlock_spin(x);
    }

    mod unmangled_fns {
        // These are just basic tests to make sure the guards work as expected
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_init() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_lock() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_unlock() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_lock_spin() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_unlock_spin() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_destroy() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_initialized() {}
        #[unsafe(no_mangle)]
        extern "C" fn fn_mtx_owned() -> u64 {
            0
        }
    }
}
