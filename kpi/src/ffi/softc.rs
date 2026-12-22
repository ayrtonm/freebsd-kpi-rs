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

use crate::bindings::{_device, cdev, device_t, malloc_type};
use crate::boxed::Box;
use crate::cdev::CDev;
use crate::device::Device;
use crate::ffi::{PinnedFields, Refcounted};
use crate::malloc::{Malloc, MallocFlags, MallocType};
use crate::prelude::*;
use core::cell::UnsafeCell;
use core::ffi::c_void;
use core::fmt::{Debug, Formatter};
use core::marker::PhantomData;
use core::mem::{MaybeUninit, forget};
use core::ops::Deref;
use core::pin::Pin;
use core::ptr::{NonNull, drop_in_place, null_mut};
use core::sync::atomic::{AtomicPtr, AtomicUsize, Ordering, fence};
use core::{fmt, ptr};

/// A softc of type `T` managed by rust.
///
/// This determines the memory layout of all driver and char device softc managed by rust drivers.
/// The driver-defined `T` is intentionally placed first to allow using rust drivers as subclasses
/// of existing C drivers.
///
/// The `T` is followed by a few extra fields to support softc that are allocated/freed by newbus,
/// allocated/freed manually for a char device or shared by both newbus and a char device.
///
/// The fields and methods of `T` can be accessed transparently which is the main way it's intended
/// to be used. If a function takes a `Ptr<T>` (e.g. a callback argument) and you have a `&Softc<T>`
/// you can call `sc.acquire_ptr()` to get a `Ptr` you can pass it. Note that newbus will check that
/// there are no dangling softc `Ptr`s after `device_detach` so you have to make sure callbacks
/// using them are quiesced to avoid a panic.
///
/// Other useful methods include `sc.device()` and `sc.cdev()` for `Device` and `CDev` references,
/// respectively. If a method takes a `Pin<&Foo>` (e.g. `mtx_init` needs a `Pin<&Mutex<U>>`) you can
/// use `sc.pin_field().my_mtx_field` to get one of its fields as a pinned reference. If you need a
/// pinned reference to the entire softc use `sc.as_pin()`.
#[repr(C)]
pub struct Softc<T> {
    // This is the softc type specified by a driver or char device. It must be first to support
    // subclass drivers. Note there may be padding between the end of the softc to ensure the next
    // field is aligned to 8 bytes.
    inner: T,
    // Each field below has the same size as `void *` in C
    // dev is only set in device_attach's init glue so we can soundly create a &mut to it there
    dev: Option<NonNull<_device>>,
    // This can change after init without the same synchronization as `dev` so it must be atomic
    pub(crate) cdev: AtomicPtr<cdev>,
    // This is only set during creation so it doesn't have to be atomic
    pub(crate) mtype: Option<NonNull<malloc_type>>,
    count: AtomicUsize,
}

unsafe impl<T: Sync> Sync for Softc<T> {}
unsafe impl<T: Send> Send for Softc<T> {}

impl<T> Softc<T> {
    /// Allocates a new softc.
    ///
    /// You cannot call `sc.device()` because this is not managed by newbus and can only call
    /// `sc.cdev()` after creating a cdev with `make_dev_args_init` and `make_dev_s`.
    pub fn alloc<M: Malloc>(t: T, mtype: M, flags: MallocFlags) -> Ptr<Softc<T>> {
        Softc::try_alloc(t, mtype, flags).unwrap()
    }

    /// Allocates a new softc, returning an error if `malloc` returns NULL.
    ///
    /// You cannot call `sc.device()` because this is not managed by newbus and can only call
    /// `sc.cdev()` after creating a cdev with `make_dev_args_init` and `make_dev_s`.
    pub fn try_alloc<M: Malloc>(t: T, mtype: M, flags: MallocFlags) -> Result<Ptr<Softc<T>>> {
        let sc = Box::try_new(
            Self {
                inner: t,
                dev: None,
                cdev: AtomicPtr::new(null_mut()),
                mtype: Some(NonNull::new(M::malloc_type().as_raw()).unwrap()),
                count: AtomicUsize::new(1),
            },
            mtype,
            flags,
        )?;
        let sc_ptr = Box::into_raw(sc);
        let res = unsafe { Ptr::<Softc<T>>::from_raw(sc_ptr) };
        Ok(res)
    }

    /// Get a `CDev` reference for the softc.
    ///
    /// Panics if this `Softc` wasn't passed to `make_dev_args_init` and `make_dev_s` or if the cdev
    /// was already destroyed with `destroy_dev`.
    pub fn cdev(&self) -> &CDev {
        let ptr = self.cdev.load(Ordering::Acquire);
        if ptr.is_null() {
            panic!("softc does not have an associated *mut cdev");
        }
        // SAFETY: The lifetime of the return value is tied to the Ptr borrow (&self)
        unsafe { ptr.cast::<CDev>().as_ref().unwrap() }
    }

    /// Get a `Device` reference for the softc.
    ///
    /// Panics if this `Softc` is not managed by newbus.
    pub fn device(&self) -> &Device {
        let ptr = match self.dev {
            Some(nonnull_dev) => nonnull_dev.as_ptr(),
            None => panic!("softc does not have an associated device_t"),
        };
        // SAFETY: The lifetime of the return value is tied to the Ptr borrow (&self)
        unsafe { ptr.cast::<Device>().as_ref().unwrap() }
    }

    /// Get a pointer to the softc.
    ///
    /// If the softc is managed by newbus you must destroy the `Ptr` before `device_detach`. You can
    /// do this by either letting it go out of scope, calling `drop(my_sc_ptr)` or quiescing the
    /// callback that took a `Ptr<Softc<T>>` (as well as recursively destroying any `Ptr`s the
    /// callback itself created). This is roughly what you have to do in C to avoid dangling
    /// pointers except here it's actually checked to avoid the problems caused by use-after-frees.
    pub fn acquire_ptr(&self) -> Ptr<Softc<T>> {
        self.count.fetch_add(1, Ordering::Relaxed);
        Ptr(NonNull::from_ref(self), PhantomData)
    }

    /// Get the softc as a pinned reference.
    pub fn as_pin(&self) -> Pin<&T> {
        unsafe { Pin::new_unchecked(&self.inner) }
    }

    /// Get a helper struct that provides access to the softc fields as pinned references.
    ///
    /// This is only available if the softc `T` struct was defined with the `define_pinned_struct!`
    /// macro.
    pub fn pin_field(&self) -> T::ProjHelper<'_>
    where
        T: PinnedFields,
    {
        self.as_pin().pin_field()
    }

    // Must be pub since device_detach glue calls it
    #[doc(hidden)]
    pub fn as_raw(sc: &Self) -> (*mut T, *mut AtomicUsize) {
        let t_ptr = ptr::from_ref(&sc.inner).cast_mut();
        (t_ptr, (&raw const sc.count).cast_mut())
    }
}

// Formats a Softc<T> as if it were a `T`
impl<T: Debug> Debug for Softc<T> {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        Debug::fmt(&self.inner, f)
    }
}

// Allows using a Softc<T> transparently as if it were a `T`
impl<T> Deref for Softc<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

unsafe impl<T> Refcounted for Softc<T> {
    fn refcount(t: &Self) -> Option<&AtomicUsize> {
        Some(&t.count)
    }
    fn acquire_ref(t: &Self) {
        t.count.fetch_add(1, Ordering::Relaxed);
    }
    unsafe fn release_ref(sc: NonNull<Self>) -> bool {
        let sc_ptr = sc.as_ptr();
        let last = unsafe { (*sc_ptr).count.fetch_sub(1, Ordering::Release) } == 1;
        if !last {
            return last;
        }
        fence(Ordering::Acquire);
        let mtype = unsafe { (*sc_ptr).mtype };
        match mtype {
            Some(mtype) => unsafe {
                drop_in_place(sc_ptr);
                free(
                    sc_ptr.cast::<c_void>(),
                    MallocType::from_raw(mtype.as_ptr()),
                );
            },
            // device_detach glue owns a reference
            None => unreachable!("released the last referene to a newbus softc"),
        }
        last
    }
}

/// An uninitialized softc.
///
/// This is only ever passed in as an argument to `device_attach`. The only methods you need are
/// `uninit_sc.device()` (analogous to `sc.device()`) and `uninit_sc.init()` which gives you a
/// `&Softc<T>`. `init` must be called exactly once otherwise `device_attach` returns ENXIO.
///
/// Note that `&Softc<T>` that gets passed in to other kobj methods provides access to the same
/// `&Device` so you don't need to explicitly have a field for the device in the softc `T` type.
/// Operations that must be done in-place (e.g. `mtx_init` since it takes a pinned reference) must
/// be done on after calling `init` by using the `&Softc<T>` it returns.
#[repr(C)]
pub struct Uninit<T>(UnsafeCell<MaybeUninit<Softc<T>>>);

impl<T> Uninit<T> {
    pub(crate) unsafe fn from_raw<'a>(sc_ptr: *mut Softc<T>, dev: device_t) -> &'a Self {
        // SAFETY: Since the softc has not been initialized we can't create a reference to the
        // entire thing. Instead we'll just write directly to the fields that need to be set here.
        // The caller ensures the softc has no aliases.
        unsafe {
            (*sc_ptr).dev = Some(NonNull::new(dev).unwrap());
            // If a softc has both a device_t and a cdev pointer, the device_t is always initialized
            // first since newbus allocates the device softc. That means there should be no case
            // where this was already non-null. We have to initialize it anyway to soundly create
            // references to the entire Softc so null is the correct value here.
            (*sc_ptr).cdev = AtomicPtr::new(null_mut());
            (*sc_ptr).mtype = None;
            sc_ptr.cast::<Self>().as_ref().unwrap()
        }
    }

    /// Get a `Device` reference for the softc.
    pub fn device(&self) -> &Device {
        // We still can't make a reference to the entire Softc<T> so calling Softc::device
        // is not an option to get a device_t.
        let sc_ptr: *const Softc<T> = self.0.get().cast();
        // SAFETY: `dev` was initialized in `from_raw`.
        let dev = unsafe { (*sc_ptr).dev };
        match dev {
            Some(nonnull_dev) => {
                // SAFETY: The lifetime of the Device matches the Uninit borrow
                unsafe { nonnull_dev.as_ptr().cast::<Device>().as_ref().unwrap() }
            }
            None => unreachable!(),
        }
    }

    /// Initialize the softc to `t`.
    ///
    /// Panics if the softc was already initialized.
    pub fn init(&self, t: T) -> &Softc<T> {
        let sc_ptr: *mut Softc<T> = self.0.get().cast();
        let count = unsafe { &(*sc_ptr).count };

        // newbus zeroes the softc so count is only nonzero after init. Uninit is !Sync so this
        // can't race.
        assert!(
            count.load(Ordering::Relaxed) == 0,
            "softc was already initialized"
        );

        unsafe {
            let inner_ptr = &raw mut (*sc_ptr).inner;
            // Use the write method to avoid calling drop on the old (zeroed) softc value
            inner_ptr.write(t);
        }

        count.store(1, Ordering::Release);

        // All fields are now initialized since `dev` was written in `from_raw` and `inner` and
        // `count` were written above.
        unsafe { sc_ptr.as_ref().unwrap() }
    }

    // Must be pub since device_attach glue calls it
    #[doc(hidden)]
    pub fn is_init(sc: &Self) -> bool {
        let sc_ptr: *mut Softc<T> = sc.0.get().cast();
        unsafe { (*sc_ptr).count.load(Ordering::Relaxed) != 0 }
    }

    // Must be pub since device_attach glue calls it
    #[doc(hidden)]
    pub fn as_raw(sc: &Self) -> (*mut T, *mut AtomicUsize) {
        let sc_ptr: *mut Softc<T> = sc.0.get().cast();
        let t_ptr = sc_ptr.cast();
        let count_ptr = unsafe { &raw mut (*sc_ptr).count };
        (t_ptr, count_ptr)
    }
}

/// A non-null pointer to a reference-counted type `T`.
///
/// This will usually be a softc (e.g. `Ptr<Softc<MyFooSoftc>>`), but also supports other types
/// (e.g. `crhold` takes a `&Ucred` and returns a `Ptr<Ucred>`). Creating a new `Ptr` increments a
/// refcount so they copies can only be made explicitly. To decrement the refcount either let the
/// `Ptr` go out of scope, call `drop(my_ptr)` or quiesce the callback that it was passed to.
///
/// If you need to store a `Ptr` in a `static` variable or a softc field keep in mind that it's
/// non-null. This means a plain `Ptr` field must start off initialized and for `static`s will never
/// drop its refcount. This is usually not what you want (e.g. you can't get a softc `Ptr` until
/// it's initialized so it couldn't have a plain `Ptr` field to itself). `Option<Ptr<T>>` is closer
/// but it requires a mutable reference to clear it which softc and `static` variables cannot
/// provide by themselves. For these cases you want a `PtrSlot` which can be set and cleared with
/// shared references. If a softc needs a `Ptr` field which can be behind a lock `Option<Ptr<T>>` is
/// appropriate.
///
/// Like `&Softc<T>`, `Ptr<T>` should mainly be used transparently as if it were a `T`. This means
/// `Ptr<Softc<T>>` provides the usual `Softc` methods like `my_sc_ptr.device()` and access to any
/// methods and fields in `T`.
///
/// If you have a softc `Ptr` and a function requires a pinned reference you can call
/// `my_sc_ptr.as_pin()` to get a `Pin<&T>` or `my_sc_ptr.pin_field().some_field` to get a
/// `Pin<&SomeField>`. Non-softc `Ptr`s may not have these methods available.
#[repr(C)]
#[derive(Debug)]
pub struct Ptr<T: Refcounted>(pub(crate) NonNull<T>, PhantomData<T>);

impl<T> Ptr<Softc<T>> {
    pub fn as_pin(&self) -> Pin<&T> {
        unsafe { Pin::new_unchecked(&self.0.as_ref().inner) }
    }

    pub fn pin_field(&self) -> T::ProjHelper<'_>
    where
        T: PinnedFields,
    {
        self.as_pin().pin_field()
    }
}

impl<T: Refcounted> Ptr<T> {
    pub fn from_ref(t: &T) -> Self {
        Refcounted::acquire_ref(t);
        Self(NonNull::from(t), PhantomData)
    }

    pub fn as_raw(t: &Self) -> *mut T {
        t.0.as_ptr()
    }

    pub fn ptr_eq(a: &Self, b: &Self) -> bool {
        a.0 == b.0
    }

    pub fn into_raw(t: Self) -> *mut T {
        let ptr = t.0.as_ptr();
        forget(t);
        ptr
    }

    pub unsafe fn from_raw(ptr: *mut T) -> Self {
        Self(NonNull::new(ptr).unwrap(), PhantomData)
    }
}

// Releases the refcount when Ptr goes out of scope
impl<T: Refcounted> Drop for Ptr<T> {
    fn drop(&mut self) {
        unsafe { T::release_ref(self.0) };
    }
}

impl<T: Refcounted> Deref for Ptr<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        // SAFETY: The pointee is freed in device_detach, but the KPI glue for it panics if there is
        // an outstanding softc Ptr when it's ready to free it. The return value lifetime is tied
        // to the Ptr borrow.
        unsafe { self.0.as_ref() }
    }
}

unsafe impl<T: Refcounted + Sync + Send> Sync for Ptr<T> {}
unsafe impl<T: Refcounted + Sync + Send> Send for Ptr<T> {}

/// An `Option<Ptr<T>>` that can be set and cleared with a shared reference.
///
/// Unlike `Ptr<T>`, `PtrSlot<T>` cannot be used directly like a `T`. You must call
/// `my_ptr_slot.take()` to get an `Option<Ptr<T>>` and clear out the slot in the process. If the
/// result is `Some(the_ptr)` you can use that transparently like a `T`. If you'll need to reuse the
/// `Ptr` call `my_ptr_slot.swap(the_ptr)` afterwards to set the slot again. Use this if you need a
/// softc with a pointer to itself and the field cannot be behind a lock.
#[repr(C)]
#[derive(Debug)]
pub struct PtrSlot<T: Refcounted>(pub(crate) AtomicPtr<T>, PhantomData<Ptr<T>>);

impl<T: Refcounted> PtrSlot<T> {
    /// Creates an empty `PtrSlot`.
    pub const fn new() -> PtrSlot<T> {
        PtrSlot(AtomicPtr::new(null_mut()), PhantomData)
    }

    pub fn is_empty(&self) -> bool {
        self.0.load(Ordering::Acquire).is_null()
    }

    pub fn matches_addr(&self, ptr: *mut T) -> bool {
        let cur = self.0.load(Ordering::Acquire);
        cur == ptr
    }

    /// Takes a `Ptr` out of the slot leaving it empty in the process.
    ///
    /// Returns `None` if the slot was already empty.
    pub fn take(&self) -> Option<Ptr<T>> {
        let ptr = self.0.swap(null_mut(), Ordering::Acquire);
        if ptr.is_null() {
            return None;
        }
        Some(unsafe { Ptr::from_raw(ptr) })
    }

    /// Swaps a new `Ptr` into the slot returning whatever was previously there.
    ///
    /// Use this if you need to set the slot and just ignore the return value.
    pub fn swap(&self, ptr: Ptr<T>) -> Option<Ptr<T>> {
        let new_ptr = Ptr::into_raw(ptr);
        let old_ptr = self.0.swap(new_ptr, Ordering::AcqRel);
        if old_ptr.is_null() {
            return None;
        }
        Some(unsafe { Ptr::from_raw(old_ptr) })
    }
}

impl<T: Refcounted> Default for PtrSlot<T> {
    fn default() -> Self {
        Self::new()
    }
}

// When the PtrSlot goes out of scope this releases the `Ptr` refcount if the slot was not empty
impl<T: Refcounted> Drop for PtrSlot<T> {
    fn drop(&mut self) {
        let _ptr = self.take();
    }
}
