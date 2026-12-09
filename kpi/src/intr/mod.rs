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
use crate::bindings::{callout, callout_func_t, ich_func_t, intr_config_hook};
use crate::ffi::{Ptr, PtrSlot, Refcounted, Softc};
use crate::module::MODULE_REFS;
use crate::prelude::*;
use crate::sync::RawSpinLock;
use core::cell::UnsafeCell;
use core::ffi::{c_int, c_void};
use core::marker::PhantomPinned;
use core::mem::transmute;
use core::pin::Pin;
use core::sync::atomic::Ordering;

#[cfg(feature = "intrng")]
mod intrng;

#[repr(C)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct IntrType(pub c_int);

#[repr(C)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct IntrFlags(pub c_int);

#[doc(inline)]
#[cfg(feature = "intrng")]
pub use intrng::*;

#[derive(Debug)]
pub struct ConfigHook<T: Refcounted> {
    inner: UnsafeCell<intr_config_hook>,
    slot: PtrSlot<T>,
    _marker: PhantomPinned,
}

impl<T: Refcounted> Default for ConfigHook<T> {
    fn default() -> Self {
        Self::new()
    }
}

unsafe impl<T: Refcounted + Sync + Send> Sync for ConfigHook<T> {}
unsafe impl<T: Refcounted + Sync + Send> Send for ConfigHook<T> {}

pub type ConfigHookFn<T> = extern "C" fn(&T);

impl<T: Refcounted> ConfigHook<T> {
    pub fn new() -> Self {
        let c_hook = intr_config_hook::default();
        Self {
            inner: UnsafeCell::new(c_hook),
            slot: PtrSlot::new(),
            _marker: PhantomPinned,
        }
    }
}

impl<T: Refcounted> Drop for ConfigHook<T> {
    fn drop(&mut self) {
        // C might hold pointers to self.inner so we need to disestablish a hook if it's dropped
        // before it runs. If the slot is not empty its refcount gets released automatically in its
        // drop
        config_intrhook_disestablish(self)
    }
}

pub type CalloutFn<T> = extern "C" fn(&T);

#[derive(Debug)]
pub struct Callout<T: Refcounted> {
    inner: UnsafeCell<callout>,
    lock: RawSpinLock,
    slot: PtrSlot<T>,
    _marker: PhantomPinned,
}

unsafe impl<T: Refcounted + Send + Sync> Sync for Callout<T> {}
unsafe impl<T: Refcounted + Send + Sync> Send for Callout<T> {}

impl<T: Refcounted> Callout<T> {
    pub fn new() -> Self {
        let mut c = callout::default();
        unsafe {
            bindings::callout_init(&raw mut c, 1 /* always mpsafe */)
        };
        Self {
            inner: UnsafeCell::new(c),
            lock: RawSpinLock::new(),
            slot: PtrSlot::new(),
            _marker: PhantomPinned,
        }
    }
}

impl<T: Refcounted> Default for Callout<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: Refcounted> Drop for Callout<T> {
    fn drop(&mut self) {
        callout_drain(self);
    }
}

#[repr(C)]
#[derive(Debug, Default)]
pub struct Channel(u8);

impl Channel {
    pub const fn new() -> Self {
        Self(0)
    }
    pub fn get_ptr(&self) -> *mut c_void {
        let ptr = &raw const self.0;
        ptr.cast::<c_void>().cast_mut()
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct Priority(pub i32);

#[doc(inline)]
pub use wrappers::*;

#[doc(hidden)]
pub mod wrappers {
    use super::*;
    use core::ffi::CStr;

    gen_newtype! {
        IntrType as i32,
        INTR_TYPE_TTY,
        INTR_TYPE_BIO,
        INTR_TYPE_NET,
        INTR_TYPE_CAM,
        INTR_TYPE_MISC,
        INTR_TYPE_CLK,
        INTR_TYPE_AV,
    }
    gen_newtype! {
        IntrFlags as i32,
        INTR_EXCL,
        INTR_MPSAFE,
        INTR_ENTROPY,
        INTR_SLEEPABLE,
        INTR_MD1,
        INTR_MD2,
        INTR_MD3,
        INTR_MD4,
    }

    gen_newtype! {
        Priority as i32,
        PRI_MIN,
        PRI_MAX,
        PRI_MIN_ITHD,
        //PRI_MAX_ITHD,
        PI_REALTIME,
        PI_INTR,
        PI_AV,
        PI_NET,
        PI_DISK,
        PI_TTY,
        PI_DULL,
        PI_SOFT,
        PI_SOFTCLOCK,
        //PI_SWI,

        PRI_MIN_REALTIME,
        //PRI_MAX_REALTIME,

        PRI_MIN_KERN,
        //PRI_MAX_KERN,

        PSWP,
        PVM,
        PINOD,
        PRIBIO,
        PVFS,
        PZERO,
        PSOCK,
        PWAIT,
        PLOCK,
        PPAUSE,

        PRI_MIN_TIMESHARE,
        //PRI_MAX_TIMESHARE,

        PUSER,

        PRI_MIN_IDLE,
        PRI_MAX_IDLE,
    }

    #[doc(inline)]
    #[cfg(feature = "intrng")]
    pub use intrng::wrappers::*;

    // C retains pointers to the hook so the arg needs Pin so Drop is guaranteed so run before the
    // hook's memory is reused.
    pub fn config_intrhook_establish<T: Refcounted>(
        hook: Pin<&ConfigHook<T>>,
        func: ConfigHookFn<T>,
        arg: Ptr<T>,
    ) -> Result<()> {
        let arg_ptr = Ptr::as_raw(&arg);
        // Check if there was already a pointer in the slot
        if let Some(old) = hook.slot.swap(arg) {
            // If there was then put it back and just drop the arg Ptr that was passed in
            hook.slot.swap(old);
            return Err(EBUSY);
        }
        let c_hook = hook.inner.get();
        unsafe {
            (*c_hook).ich_arg = arg_ptr.cast::<c_void>();
            (*c_hook).ich_func = transmute::<Option<ConfigHookFn<T>>, ich_func_t>(Some(func));
        }
        let res = unsafe { bindings::config_intrhook_establish(c_hook) };
        if res != 0 {
            hook.slot.take();
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn config_intrhook_disestablish<T: Refcounted>(hook: &ConfigHook<T>) {
        if let Some(_ptr) = hook.slot.take() {
            unsafe { bindings::config_intrhook_disestablish(hook.inner.get()) };
        }
    }

    pub fn callout_drain<T: Refcounted>(c: &Callout<T>) {
        let c_guard = c.lock.lock();
        let slot_value = c.slot.take();
        drop(c_guard);
        let Some(ptr) = slot_value else {
            return;
        };
        let _res = unsafe { bindings::fn_callout_drain(c.inner.get()) };
        drop(ptr);
        MODULE_REFS.fetch_sub(1, Ordering::Release);
    }

    pub fn callout_reset<T: Refcounted>(
        c: Pin<&Callout<T>>,
        ticks: u32,
        func: CalloutFn<T>,
        arg: Ptr<T>,
    ) -> Result<()> {
        let ticks = ticks.try_into().map_err(|_| EINVAL)?;
        let arg_ptr = Ptr::as_raw(&arg);
        let _c_guard = c.lock.lock();
        if c.slot.is_empty() {
            c.slot.swap(arg);
            MODULE_REFS.fetch_add(1, Ordering::Relaxed);
        } else if c.slot.matches_addr(arg_ptr) {
            drop(arg);
        } else {
            return Err(EBUSY);
        };
        let c_callout = c.inner.get();
        let func = unsafe { transmute::<Option<CalloutFn<T>>, callout_func_t>(Some(func)) };

        let _pending =
            unsafe { bindings::fn_callout_reset(c_callout, ticks, func, arg_ptr.cast::<c_void>()) };
        Ok(())
    }

    pub fn callout_schedule<T: Refcounted>(c: Pin<&Callout<T>>, ticks: u32) -> Result<()> {
        let ticks = ticks.try_into().map_err(|_| EINVAL)?;
        let _c_guard = c.lock.lock();
        if c.slot.is_empty() {
            return Err(EINVAL);
        }
        let _pending = unsafe { bindings::callout_schedule(c.inner.get(), ticks) };
        Ok(())
    }

    pub fn tsleep(
        chan: &Channel,
        new_priority: Option<Priority>,
        wmesg: &CStr,
        timo: i32,
    ) -> Result<()> {
        let wmesg_ptr = wmesg.as_ptr();
        let priority = match new_priority {
            Some(Priority(p)) => p,
            None => 0,
        };
        let res = unsafe { bindings::fn_tsleep(chan.get_ptr(), priority, wmesg_ptr, timo) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn wakeup(chan: &Channel) {
        unsafe { bindings::wakeup(chan.get_ptr()) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::define_driver;
    use crate::device::{BusProbe, Device, DeviceIf};
    use crate::ffi::Uninit;
    use crate::tests::{DriverManager, LoudDrop};

    define_pinned_struct! {
        #[repr(C)]
        pub struct HookSoftc {
            hook: ConfigHook<Softc<HookSoftc>>,
            _loud: LoudDrop,
        }
    }
    impl DeviceIf for HookDriver {
        type Softc = HookSoftc;
        fn device_probe(dev: &Device) -> Result<BusProbe> {
            if !ofw_bus_is_compatible(dev, c"intr,hook_driver") {
                return Err(ENXIO);
            }
            Ok(BUS_PROBE_DEFAULT)
        }
        fn device_attach(uninit_sc: &Uninit<Self::Softc>) -> Result<()> {
            let hook = ConfigHook::new();
            let _loud = LoudDrop;
            let sc = uninit_sc.init(HookSoftc { hook, _loud });
            config_intrhook_establish(
                sc.pin_field().hook,
                hook_driver_deferred_attach,
                sc.acquire_ptr(),
            )
            .unwrap();
            Ok(())
        }
        fn device_detach(_sc: &Softc<Self::Softc>) -> Result<()> {
            Ok(())
        }
    }

    extern "C" fn hook_driver_deferred_attach(sc: &Softc<HookSoftc>) {
        println!("called config hook rust function/deferred_attach");
        config_intrhook_disestablish(&sc.hook);
    }

    #[test]
    fn run_hook() {
        let mut m = DriverManager::new();
        m.add_test_device(c"intr,hook_driver");
        m.add_test_driver::<HookDriver>();
        m.probe_all();
        m.attach_all();
        m.trigger_config_hooks();
        m.detach_all();
    }

    define_driver!(
        static hook_driver: HookDriver = {
            name: c"hook_driver",
        }
        static hook_driver_methods = {
            device_probe: hook_driver_probe,
            device_attach: hook_driver_attach,
            device_detach: hook_driver_detach,
        }
    );
}
