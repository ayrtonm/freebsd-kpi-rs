/*-
 * SPDX-License-Identifier: BSD-2-Clause
 *
 * Copyright (c) 2026 Ayrton Muñoz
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
use crate::bindings::sx;
use crate::intr::Channel;
use crate::prelude::*;
use core::cell::UnsafeCell;
use core::ffi::{CStr, c_int};
use core::marker::{PhantomData, PhantomPinned};
use core::mem::drop;
use core::ops::{Deref, DerefMut};

pub struct SxSharedGuard<'a, T> {
    lock: &'a SxLock<T>,
    // Alternative to `impl !Send for SxSharedGuard {}`
    _marker: PhantomData<*const ()>,
}

unsafe impl<'a, T: Sync> Sync for SxSharedGuard<'a, T> {}

impl<T> Deref for SxSharedGuard<'_, T> {
    type Target = T;

    fn deref(&self) -> &T {
        unsafe { self.lock.data.get().as_ref().unwrap() }
    }
}

impl<T> Drop for SxSharedGuard<'_, T> {
    fn drop(&mut self) {
        let sx_ptr = self.lock.inner.get();
        unsafe { bindings::fn_sx_sunlock(sx_ptr) }
    }
}

pub struct SxExclusiveGuard<'a, T> {
    lock: &'a SxLock<T>,
    // Alternative to `impl !Send for SxExclusiveGuard {}`
    _marker: PhantomData<*const ()>,
}

unsafe impl<'a, T: Sync> Sync for SxExclusiveGuard<'a, T> {}

impl<T> Deref for SxExclusiveGuard<'_, T> {
    type Target = T;

    fn deref(&self) -> &T {
        unsafe { self.lock.data.get().as_ref().unwrap() }
    }
}

impl<T> DerefMut for SxExclusiveGuard<'_, T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        unsafe { self.lock.data.get().as_mut().unwrap() }
    }
}

impl<T> Drop for SxExclusiveGuard<'_, T> {
    fn drop(&mut self) {
        let sx_ptr = self.lock.inner.get();
        unsafe { bindings::fn_sx_xunlock(sx_ptr) }
    }
}

unsafe impl<T: Send + Sync> Send for SxLock<T> {}
unsafe impl<T: Send + Sync> Sync for SxLock<T> {}

#[derive(Debug, Default)]
pub struct SxLock<T> {
    inner: UnsafeCell<sx>,
    data: UnsafeCell<T>,
    _marker: PhantomPinned,
}

impl<T> SxLock<T> {
    pub fn new(t: T) -> Self {
        Self {
            inner: UnsafeCell::new(sx::default()),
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

#[doc(inline)]
pub use wrappers::*;

#[doc(hidden)]
pub mod wrappers {
    use super::*;
    use core::pin::Pin;

    pub fn sx_init<T>(lock: Pin<&SxLock<T>>, name: &'static CStr) {
        let name_ptr = name.as_ptr();
        let sx_ptr = lock.inner.get();
        unsafe { bindings::fn_sx_init(sx_ptr, name_ptr) }
    }

    pub fn sx_slock<T>(lock: &SxLock<T>) -> SxSharedGuard<'_, T> {
        let sx_ptr = lock.inner.get();
        unsafe { bindings::fn_sx_slock(sx_ptr) };
        SxSharedGuard {
            lock,
            _marker: PhantomData,
        }
    }

    pub fn sx_xlock<T>(lock: &SxLock<T>) -> SxExclusiveGuard<'_, T> {
        let sx_ptr = lock.inner.get();
        // Allowing recursive mutex would let you create multiple &mut T to the same thing
        unsafe {
            if bindings::fn_sx_xlocked(sx_ptr) != 0 {
                panic!("sx_xlock called again on sx lock held by current thread");
            }
            bindings::fn_sx_xlock(sx_ptr)
        };
        SxExclusiveGuard {
            lock,
            _marker: PhantomData,
        }
    }

    pub fn sx_sleep<'a, T>(
        chan: &Channel,
        guard: SxExclusiveGuard<'a, T>,
        pri: c_int,
        wmesg: &CStr,
        timo: i32,
    ) -> (SxExclusiveGuard<'a, T>, Result<()>) {
        let lock = guard.lock;
        let sx_ptr = lock.inner.get();

        core::mem::forget(guard);

        let res =
            unsafe { bindings::fn_sx_sleep(chan.get_ptr(), sx_ptr, pri, wmesg.as_ptr(), timo) };

        let new_guard = SxExclusiveGuard {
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

    pub fn sx_sunlock<T>(guard: SxSharedGuard<T>) {
        drop(guard)
    }

    pub fn sx_xunlock<T>(guard: SxExclusiveGuard<T>) {
        drop(guard)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::boxed::Box;

    #[test]
    fn basic_sx_exclusive() {
        let lock = Box::pin(SxLock::new(4u32));
        sx_init(lock.as_ref(), c"test");
        let mut x = sx_xlock(&lock);
        *x += 1;
        sx_xunlock(x);
    }

    #[test]
    fn basic_sx_shared() {
        let lock = Box::pin(SxLock::new(4u32));
        sx_init(lock.as_ref(), c"test");
        let x = sx_slock(&lock);
        assert_eq!(*x, 4);
        sx_sunlock(x);
    }

    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_init() {}
    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_slock() {}
    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_xlock() {}
    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_sunlock() {}
    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_xunlock() {}
    #[unsafe(no_mangle)]
    extern "C" fn fn_sx_xlocked() -> u64 {
        0
    }
}
