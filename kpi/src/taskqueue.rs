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
use crate::bindings::{task, task_fn_t, taskqueue};
use crate::ffi::{ArrayCString, Ptr, PtrSlot, Refcounted};
use crate::intr::Priority;
use crate::malloc::MallocFlags;
use crate::module::MODULE_REFS;
use crate::prelude::*;
use core::cell::UnsafeCell;
use core::ffi::c_void;
use core::marker::PhantomPinned;
use core::mem::transmute;
use core::pin::Pin;
use core::ptr::null_mut;
use core::sync::atomic::{AtomicBool, AtomicPtr, AtomicUsize, Ordering, fence};

/// A pointer to a taskqueue struct.
///
/// taskqueue_* functions rely on **the pointer's** address (read &sc->sc_taskq, not the address
/// that sc->sc_taskq points to) being stable so they take a Pin<&Taskqueue> argument. To get a
/// Pin<&Taskqueue> from a Taskqueue softc field use `proj!(&sc.sc_taskq)`.
#[derive(Debug)]
pub struct Taskqueue {
    inner: AtomicPtr<taskqueue>,
    _pin: PhantomPinned,
}

impl Taskqueue {
    pub fn new() -> Self {
        Self {
            inner: AtomicPtr::new(null_mut()),
            _pin: PhantomPinned,
        }
    }

    fn ptr(&self) -> *mut taskqueue {
        self.inner.load(Ordering::Relaxed)
    }
}

impl Drop for Taskqueue {
    fn drop(&mut self) {
        let ptr = self.ptr();
        if !ptr.is_null() {
            // taskqueue_free may block which I'd like to avoid in Drop impls. Requiring the user
            // call it manually and panicking if they did not is the only reasonable thing to do.
            panic!("Taskqueue dropped without being freed");
        }
    }
}

pub type TaskFn<T> = extern "C" fn(&T, u32);

#[derive(Debug)]
pub struct Task<T: Refcounted> {
    inner: UnsafeCell<task>,
    slot: PtrSlot<T>,
    queue: AtomicPtr<taskqueue>,
    enqueue_counter: AtomicUsize,
    busy: AtomicBool,
    _pin: PhantomPinned,
}

unsafe impl<T: Refcounted + Send + Sync> Sync for Task<T> {}
unsafe impl<T: Refcounted + Send + Sync> Send for Task<T> {}

impl<T: Refcounted> Task<T> {
    pub fn new() -> Self {
        Self {
            inner: UnsafeCell::new(task::default()),
            slot: PtrSlot::new(),
            queue: AtomicPtr::new(null_mut()),
            enqueue_counter: AtomicUsize::new(0),
            busy: AtomicBool::new(false),
            _pin: PhantomPinned,
        }
    }

    pub fn init(&self, func: TaskFn<T>, arg: Ptr<T>) -> Result<()> {
        if self
            .busy
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            return Err(EBUSY);
        }
        if !self.slot.is_empty() || !self.queue.load(Ordering::SeqCst).is_null() {
            self.busy.store(false, Ordering::Release);
            return Err(EBUSY);
        }
        let ctx = Ptr::as_raw(&arg);
        let func = unsafe { transmute::<Option<TaskFn<T>>, task_fn_t>(Some(func)) };
        unsafe {
            let c_task = self.inner.get();
            (*c_task).ta_context = ctx.cast::<c_void>();
            (*c_task).ta_func = func;
        };
        MODULE_REFS.fetch_add(1, Ordering::Relaxed);
        self.slot.swap(arg);
        self.busy.store(false, Ordering::Release);
        Ok(())
    }
}

impl<T: Refcounted> Default for Task<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: Refcounted> Drop for Task<T> {
    fn drop(&mut self) {
        if !self.queue.get_mut().is_null() {
            panic!("Task dropped without calling taskqueue_drain")
        }
        if let Some(ptr) = self.slot.take() {
            drop(ptr);
            MODULE_REFS.fetch_sub(1, Ordering::Release);
        }
    }
}

#[doc(inline)]
pub use wrappers::*;

#[doc(hidden)]
pub mod wrappers {
    use super::*;

    pub fn taskqueue_create(
        name: ArrayCString,
        flags: MallocFlags,
        queue: Pin<&Taskqueue>,
    ) -> Result<()> {
        // This gets cast to a *mut c_void so annotate the src pointer type out of an abundance of
        // caution in case the context were to change.
        let ctx: *mut *mut taskqueue = queue.inner.as_ptr();

        let enqueue = Some(bindings::taskqueue_thread_enqueue as _);
        let res = unsafe {
            bindings::taskqueue_create(
                name.as_c_str().as_ptr(),
                flags.0,
                enqueue,
                ctx.cast::<c_void>(),
            )
        };
        if res.is_null() {
            return Err(ENULLPTR);
        };
        queue.inner.store(res, Ordering::Relaxed);
        Ok(())
    }

    pub fn taskqueue_create_fast(
        name: ArrayCString,
        flags: MallocFlags,
        queue: Pin<&Taskqueue>,
    ) -> Result<()> {
        // This gets cast to a *mut c_void so annotate the src pointer type out of an abundance of
        // caution in case the context were to change.
        let ctx: *mut *mut taskqueue = queue.inner.as_ptr();

        let enqueue = Some(bindings::taskqueue_thread_enqueue as _);
        let res = unsafe {
            bindings::taskqueue_create_fast(
                name.as_c_str().as_ptr(),
                flags.0,
                enqueue,
                ctx.cast::<c_void>(),
            )
        };
        if res.is_null() {
            return Err(ENULLPTR);
        };
        queue.inner.store(res, Ordering::Relaxed);
        Ok(())
    }

    pub fn taskqueue_start_threads(
        queue: &Taskqueue,
        count: usize,
        prio: Priority,
        name: ArrayCString,
    ) -> Result<()> {
        if queue.ptr().is_null() {
            return Err(EDOOFUS);
        }
        let queuep = queue.inner.as_ptr();
        let res = unsafe {
            bindings::taskqueue_start_threads(
                queuep,
                count.try_into().unwrap(),
                prio.0,
                name.as_c_str().as_ptr(),
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn taskqueue_enqueue<T: Refcounted>(queue: &Taskqueue, ta: Pin<&Task<T>>) -> Result<()> {
        let queuep = queue.ptr();
        if queuep.is_null() {
            return Err(EINVAL);
        }
        // increment first so drain waits
        ta.enqueue_counter.fetch_add(1, Ordering::SeqCst);
        fence(Ordering::SeqCst);
        if ta.slot.is_empty() {
            ta.enqueue_counter.fetch_sub(1, Ordering::SeqCst);
            return Err(EINVAL);
        }
        if let Err(old_queue) =
            ta.queue
                .compare_exchange(null_mut(), queuep, Ordering::SeqCst, Ordering::SeqCst)
        {
            if old_queue != queuep {
                ta.enqueue_counter.fetch_sub(1, Ordering::SeqCst);
                return Err(EBUSY);
            }
        }
        let c_task = ta.inner.get();
        let res = unsafe { bindings::taskqueue_enqueue(queuep, c_task) };
        if res != 0 {
            ta.enqueue_counter.fetch_sub(1, Ordering::SeqCst);
            return Err(ErrCode::from(res));
        }
        ta.enqueue_counter.fetch_sub(1, Ordering::SeqCst);
        Ok(())
    }

    pub fn taskqueue_drain<T: Refcounted>(queue: &Taskqueue, ta: Pin<&Task<T>>) -> Result<()> {
        while ta
            .busy
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            core::hint::spin_loop();
        }
        let Some(ptr) = ta.slot.take() else {
            ta.busy.store(false, Ordering::Release);
            return Ok(());
        };
        fence(Ordering::SeqCst);
        while ta.enqueue_counter.load(Ordering::SeqCst) != 0 {
            core::hint::spin_loop();
        }
        let queuep = ta.queue.load(Ordering::SeqCst);
        if !queuep.is_null() {
            if queuep != queue.ptr() {
                ta.slot.swap(ptr);
                ta.busy.store(false, Ordering::Release);
                return Err(EINVAL);
            }
            let c_task = ta.inner.get();
            unsafe { bindings::taskqueue_drain(queuep, c_task) };
        }
        drop(ptr);
        MODULE_REFS.fetch_sub(1, Ordering::Release);
        ta.busy.store(false, Ordering::Release);
        Ok(())
    }

    pub fn taskqueue_free(queue: &Taskqueue) -> Result<()> {
        let ptr = queue.ptr();
        if ptr.is_null() {
            return Err(EDOOFUS);
        }
        unsafe { bindings::taskqueue_free(ptr) };
        queue.inner.store(null_mut(), Ordering::Relaxed);
        Ok(())
    }
}
