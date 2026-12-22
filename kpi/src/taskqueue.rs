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
/// Some taskqueue_* functions rely on **the pointer's** address (read: &sc->sc_taskq, not the
/// address that sc->sc_taskq points to) being stable so they take a Pin<&Taskqueue> argument. To
/// get a Pin<&Taskqueue> from a Taskqueue softc field use `sc.pin_field().sc_taskq`.
#[derive(Debug)]
pub struct Taskqueue {
    inner: AtomicPtr<taskqueue>,
    // true between the start of taskqueue_create{,_fast} and end of taskqueue_free. If C fails to
    // create the taskqueue it gets reset to false. It's silly that we need a separate bool to note
    // whether inner is non-null or not, but it's necessary to prevent a potential race if there are
    // concurrent calls to taskqueue_create.
    in_use: AtomicBool,
    _pin: PhantomPinned,
}

impl Taskqueue {
    pub fn new() -> Self {
        Self {
            inner: AtomicPtr::new(null_mut()),
            in_use: AtomicBool::new(false),
            _pin: PhantomPinned,
        }
    }
}

impl Drop for Taskqueue {
    fn drop(&mut self) {
        let ptr = self.inner.get_mut();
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

    // We can't hold a sleepable lock across taskqueue_drain so we use this instead to protect the
    // slot from concurrent accesses.
    slot_locked: AtomicBool,
    slot: PtrSlot<T>,

    // The queue a task is bound to
    queue: AtomicPtr<taskqueue>,

    // Number of ongoing enqueues happening. Drain waits til this reaches zero before it starts
    enqueue_counter: AtomicUsize,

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
            slot_locked: AtomicBool::new(false),
            _pin: PhantomPinned,
        }
    }
}

impl<T: Refcounted + Sync + Send> Task<T> {
    pub fn init(&self, func: TaskFn<T>, arg: Ptr<T>) -> Result<()> {
        // if the slot is locked by drain return EBUSY. Normally drain shouldn't race Task::init so
        // this only costs an Acquire cmpxchg
        if self
            .slot_locked
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            return Err(EBUSY);
        }
        // if the Task is being re-initialized return EBUSY and clear slot_locked
        if !self.slot.is_empty() || !self.queue.load(Ordering::SeqCst).is_null() {
            self.slot_locked.store(false, Ordering::Release);
            return Err(EBUSY);
        }
        let ctx = Ptr::as_raw(&arg);
        // SAFETY: The function ABIs match up
        let func = unsafe { transmute::<Option<TaskFn<T>>, task_fn_t>(Some(func)) };
        let c_task = self.inner.get();
        // SAFETY: the slot_locked check ensures only one Task::init call gets here at any time
        unsafe {
            (*c_task).ta_context = ctx.cast::<c_void>();
            (*c_task).ta_func = func;
        };
        // We are handing C a pointer which we'll presumably want to free later on. Ptr<T>'s Drop
        // impl gets linked into each .ko so we can't unload a module until the arg gets freed or
        // irreversibly leaked.
        MODULE_REFS.fetch_add(1, Ordering::Relaxed);
        // Store the Ptr in the Task's PtrSlot. We checked the slot was empty above so there's no
        // old Ptr to drop.
        self.slot.swap(arg);
        // Clear slot_locked
        self.slot_locked.store(false, Ordering::Release);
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
            // Now that we've released our refcount to the Ptr release the refcount on the module.
            // drop(ptr); won't necessarily free the arg, so it still might not be safe to unload
            // the module. However, if some other asynchronous code path held onto a Ptr it should
            // have also incremented MODULE_REFS.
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
        if queue
            .in_use
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            return Err(EINVAL);
        }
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
            queue.in_use.store(false, Ordering::Release);
            return Err(ENULLPTR);
        };
        queue.inner.store(res, Ordering::Release);
        Ok(())
    }

    pub fn taskqueue_create_fast(
        name: ArrayCString,
        flags: MallocFlags,
        queue: Pin<&Taskqueue>,
    ) -> Result<()> {
        if queue
            .in_use
            .compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            return Err(EINVAL);
        }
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
            queue.in_use.store(false, Ordering::Release);
            return Err(ENULLPTR);
        };
        queue.inner.store(res, Ordering::Release);
        Ok(())
    }

    pub fn taskqueue_start_threads(
        queue: &Taskqueue,
        count: usize,
        prio: Priority,
        name: ArrayCString,
    ) -> Result<()> {
        let thread_count = i32::try_from(count).map_err(|_| EINVAL)?;
        if queue.inner.load(Ordering::Relaxed).is_null() {
            return Err(EDOOFUS);
        }
        let queuep = queue.inner.as_ptr();
        let res = unsafe {
            bindings::taskqueue_start_threads(
                queuep,
                thread_count,
                prio.0,
                c"%s".as_ptr(),
                name.as_c_str().as_ptr(),
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn taskqueue_enqueue<T: Refcounted>(queue: &Taskqueue, ta: Pin<&Task<T>>) -> Result<()> {
        let queuep = queue.inner.load(Ordering::Acquire);
        // Bail early if no taskqueue was created on the C side
        if queuep.is_null() {
            return Err(EINVAL);
        }
        // Increment the counter so any racing drain calls wait. We need to decrement this on all
        // return paths to let drain continue afterwards.
        ta.enqueue_counter.fetch_add(1, Ordering::SeqCst);
        fence(Ordering::SeqCst);
        // Check that the task was initialized and is not being drained
        if ta.slot.is_empty() {
            ta.enqueue_counter.fetch_sub(1, Ordering::SeqCst);
            return Err(EINVAL);
        }
        // If ta.queue is null cmpxchg queuep
        if let Err(old_queue) =
            ta.queue
                .compare_exchange(null_mut(), queuep, Ordering::SeqCst, Ordering::SeqCst)
        {
            // If ta.queue was non-null but on a different queuep bail out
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
        // Make sure Task::init isn't modifying ta.slot. Drain shouldn't race that so normally this
        // should not be contended.
        while ta
            .slot_locked
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            core::hint::spin_loop();
        }
        // Take ptr out of ta's PtrSlot. Otherwise if it's empty clear slot_locked and return
        let Some(ptr) = ta.slot.take() else {
            ta.slot_locked.store(false, Ordering::Release);
            return Ok(());
        };
        fence(Ordering::SeqCst);
        // Make sure there are no ongoing taskqueue_enqueue calls. Again drain shouldn't race
        // enqueue so don't expect contention here.
        while ta.enqueue_counter.load(Ordering::SeqCst) != 0 {
            core::hint::spin_loop();
        }
        let queuep = ta.queue.load(Ordering::SeqCst);
        if !queuep.is_null() {
            // Check that the task was bound to this queue
            if queuep != queue.inner.load(Ordering::Acquire) {
                // If it was bound to a different queue put the ptr we took out of ta.slot back in
                // and bail out.
                ta.slot.swap(ptr);
                ta.slot_locked.store(false, Ordering::Release);
                return Err(EINVAL);
            }
            // If the Task's queue matched the Taskqueue do the drain. slot_locked is kept true
            // across the taskqueue_drain call.
            let c_task = ta.inner.get();
            unsafe { bindings::taskqueue_drain(queuep, c_task) };
            // Mark the slot as not bound to the queue anymore to allow dropping Task
            ta.queue.store(null_mut(), Ordering::SeqCst);
        }
        // Release the Task's Ptr's refcount
        drop(ptr);
        // Release the refcount on the module
        MODULE_REFS.fetch_sub(1, Ordering::Release);
        // Clear slot_locked
        ta.slot_locked.store(false, Ordering::Release);
        Ok(())
    }

    pub unsafe fn taskqueue_free(queue: &Taskqueue) -> Result<()> {
        let ptr = queue.inner.load(Ordering::Acquire);
        if ptr.is_null() {
            return Err(EDOOFUS);
        }
        unsafe { bindings::taskqueue_free(ptr) };
        queue.inner.store(null_mut(), Ordering::Relaxed);
        queue.in_use.store(false, Ordering::Release);
        Ok(())
    }
}
