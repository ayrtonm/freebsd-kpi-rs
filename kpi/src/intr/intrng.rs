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

use crate::bindings::{
    cpuset_t, intr_irq_filter_t, intr_irqsrc, intr_map_data, intr_map_data_fdt, pcell_t, trapframe,
};
use crate::bus::{Filter, Resource};
use crate::device::{Device, DeviceIf};
use crate::ffi::{ArrayCString, Ptr, Refcounted, Softc, SubClass};
use crate::kobj::AsRustType;
use crate::ofw::XRef;
use crate::prelude::*;
use crate::{ErrCode, define_interface};
use core::ffi::{c_int, c_void};
use core::mem::transmute;
use core::pin::Pin;

#[repr(C)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct IntrRoot(c_int);

#[repr(C)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct IntrIsrcf(pub c_int);

impl AsRustType<'_, MapData> for *mut intr_map_data {
    unsafe fn as_rust_type(&self) -> MapData {
        MapData::new(*self)
    }
}

impl AsRustType<'_, IntrRoot> for u32 {
    unsafe fn as_rust_type(&self) -> IntrRoot {
        IntrRoot(*self as i32)
    }
}

pub type IrqFilter<T> = extern "C" fn(&T) -> Filter;

define_interface! {
    in PicIf
    unsafe fn pic_setup_intr(dev: device_t, isrc: *mut intr_irqsrc, res: *mut resource, data: *mut intr_map_data) -> int,
        with desc pic_setup_intr_desc
        and typedef pic_setup_intr_t;
    unsafe fn pic_teardown_intr(dev: device_t, isrc: *mut intr_irqsrc, res: *mut resource, data: *mut intr_map_data) -> int,
        with desc pic_teardown_intr_desc
        and typedef pic_teardown_intr_t;
    unsafe fn pic_enable_intr(dev: device_t, isrc: *mut intr_irqsrc),
        with desc pic_enable_intr_desc
        and typedef pic_enable_intr_t;
    unsafe fn pic_disable_intr(dev: device_t, isrc: *mut intr_irqsrc),
        with desc pic_disable_intr_desc
        and typedef pic_disable_intr_t;
    unsafe fn pic_post_filter(dev: device_t, isrc: *mut intr_irqsrc),
        with desc pic_post_filter_desc
        and typedef pic_post_filter_t;
    unsafe fn pic_post_ithread(dev: device_t, isrc: *mut intr_irqsrc),
        with desc pic_post_ithread_desc
        and typedef pic_post_ithread_t;
    unsafe fn pic_pre_ithread(dev: device_t, isrc: *mut intr_irqsrc),
        with desc pic_pre_ithread_desc
        and typedef pic_pre_ithread_t;
    unsafe fn pic_bind_intr(dev: device_t, isrc: *mut intr_irqsrc)
        -> int, with
        desc pic_bind_intr_desc and typedef pic_bind_intr_t;
    unsafe fn pic_init_secondary(dev: device_t, root: u32),
        with desc pic_init_secondary_desc
        and typedef pic_init_secondary_t;
    unsafe fn pic_ipi_send(dev: device_t, isrc: *mut intr_irqsrc, cpus: cpuset_t, ipi: u32),
        with desc pic_ipi_send_desc
        and typedef pic_ipi_send_t;
}

#[doc(hidden)]
#[macro_export]
macro_rules! pic_map_intr {
    (get_desc) => {
        $crate::bindings::pic_map_intr_desc
    };
    ($driver_ty:ident $impl_fn_name:ident) => {
        #[allow(unused_mut)]
        #[unsafe(no_mangle)]
        pub unsafe extern "C" fn $impl_fn_name(
            dev: device_t,
            data: *mut intr_map_data,
            isrcp: *mut *mut intr_irqsrc,
        ) -> c_int {
            //let typedef_val = pic_map_intr_t::default();
            //let typedef_id = typedef_val.type_id();
            //let this_fn_id = TypeId::of::<Option<
            //assert!(typedef_id == this_fn_id);
            use core::pin::Pin;
            use $crate::bindings;
            use $crate::kobj::{AsCType, AsRustType, KobjLayout};

            let void_ptr = unsafe { bindings::device_get_softc(dev) };
            let sc_ptr = void_ptr.cast::<<$driver_ty as KobjLayout>::Layout>();
            let sc_ref = unsafe { sc_ptr.as_ref().unwrap() };
            let data = data.as_rust_type();
            let res = match <$driver_ty as PicIf>::pic_map_intr(sc_ref, data) {
                Ok(isrc_ref) => {
                    unsafe {
                        *isrcp = base!(&isrc_ref);
                    }
                    0
                }
                Err(e) => e.as_c_type(),
            };
            return res;
        }
    };
}

#[doc(hidden)]
#[macro_export]
macro_rules! pic_ipi_setup {
    (get_desc) => {
        $crate::bindings::pic_ipi_setup_desc
    };
    ($driver_ty:ident $impl_fn_name:ident) => {
        #[allow(unused_mut)]
        #[unsafe(no_mangle)]
        pub unsafe extern "C" fn $impl_fn_name(
            dev: device_t,
            ipi: u32,
            isrcp: *mut *mut intr_irqsrc,
        ) -> c_int {
            //let typedef_val = pic_ipi_setup_t::default();
            //let typedef_id = typedef_val.type_id();
            //let this_fn_id = TypeId::of::<Option<
            //assert!(typedef_id == this_fn_id);
            use core::pin::Pin;
            use $crate::bindings;
            use $crate::kobj::{AsCType, AsRustType, KobjLayout};

            let void_ptr = unsafe { bindings::device_get_softc(dev) };
            let sc_ptr = void_ptr.cast::<<$driver_ty as KobjLayout>::Layout>();
            let sc_ref = unsafe { sc_ptr.as_ref().unwrap() };
            let res = match <$driver_ty as PicIf>::pic_ipi_setup(sc_ref, ipi) {
                Ok(isrc_ref) => {
                    unsafe {
                        *isrcp = base!(&isrc_ref);
                    }
                    0
                }
                Err(e) => e.as_c_type(),
            };
            return res;
        }
    };
}

pub type IrqSrc<T> = SubClass<intr_irqsrc, T>;

/// The PIC interface defined by pic_if.m
#[diagnostic::on_unimplemented(message = "
Implement the device interface trait and define the softc as follows

```
use kpi::intr::PicIf;

pub struct {Self}IrqSrcFields {{ /* intr_irqsrc subclass fields go here */ }}

impl PicIf for {Self} {{
    type IrqSrcFields = {Self}IrqSrcFields;
}}
```
")]
#[allow(unused_variables)]
pub trait PicIf: DeviceIf {
    type IrqSrcFields;
    fn pic_setup_intr(
        sc: &Softc<Self::Softc>,
        isrc: &IrqSrc<Self::IrqSrcFields>,
        res: Resource,
        data: MapData,
    ) -> Result<()> {
        unimplemented!()
    }
    fn pic_teardown_intr(
        sc: &Softc<Self::Softc>,
        isrc: &IrqSrc<Self::IrqSrcFields>,
        res: Resource,
        data: MapData,
    ) -> Result<()> {
        unimplemented!()
    }
    fn pic_map_intr(
        sc: &Softc<Self::Softc>,
        data: MapData,
    ) -> Result<Pin<&IrqSrc<Self::IrqSrcFields>>> {
        unimplemented!()
    }
    fn pic_enable_intr(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) {
        unimplemented!()
    }
    fn pic_disable_intr(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) {
        unimplemented!()
    }
    fn pic_post_filter(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) {
        unimplemented!()
    }
    fn pic_post_ithread(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) {
        unimplemented!()
    }
    fn pic_pre_ithread(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) {
        unimplemented!()
    }
    fn pic_bind_intr(sc: &Softc<Self::Softc>, isrc: &IrqSrc<Self::IrqSrcFields>) -> Result<()> {
        unimplemented!()
    }
    fn pic_init_secondary(sc: &Softc<Self::Softc>, root: IntrRoot) {
        unimplemented!()
    }
    fn pic_ipi_setup(
        sc: &Softc<Self::Softc>,
        ipi: u32,
    ) -> Result<Pin<&IrqSrc<Self::IrqSrcFields>>> {
        unimplemented!()
    }
    fn pic_ipi_send(
        sc: &Softc<Self::Softc>,
        isrc: &IrqSrc<Self::IrqSrcFields>,
        cpus: &cpuset_t,
        ipi: u32,
    ) {
        unimplemented!()
    }
}

#[derive(Debug)]
pub enum MapData {
    ACPI,
    FDT(MapDataFDT),
    GPIO,
    MSI,
    Unknown,
}

#[derive(Debug)]
pub struct MapDataFDT(*const intr_map_data_fdt);

impl MapDataFDT {
    pub fn cells(&self) -> &[pcell_t] {
        let fdt_data_ref = unsafe { self.0.as_ref().unwrap() };
        unsafe { fdt_data_ref.cells.as_slice(fdt_data_ref.ncells as usize) }
    }
}

impl MapData {
    pub fn new(map_data_ptr: *mut intr_map_data) -> Self {
        let ty = unsafe { (*map_data_ptr).type_ };
        match ty {
            bindings::INTR_MAP_DATA_ACPI => Self::ACPI,
            bindings::INTR_MAP_DATA_FDT => {
                let fdt_data_ptr = map_data_ptr as *const intr_map_data_fdt;
                Self::FDT(MapDataFDT(fdt_data_ptr))
            }
            bindings::INTR_MAP_DATA_GPIO => Self::GPIO,
            bindings::INTR_MAP_DATA_MSI => Self::MSI,
            _ => Self::Unknown,
        }
    }
}

#[doc(inline)]
pub use wrappers::*;

#[doc(hidden)]
pub mod wrappers {
    use super::*;

    gen_newtype! {
        IntrRoot as i32,
        INTR_ROOT_IRQ,
        INTR_ROOT_FIQ,
    }

    gen_newtype! {
        IntrIsrcf as i32,
        INTR_ISRCF_IPI,
        INTR_ISRCF_PPI,
        INTR_ISRCF_BOUND,
    }

    pub fn intr_isrc_register<T>(
        isrc: Pin<&IrqSrc<T>>,
        dev: &Device,
        flags: Option<IntrIsrcf>,
        name: &ArrayCString,
    ) -> Result<()> {
        let flags = flags.map(|f| f.0 as u32).unwrap_or(0);
        let isrc_ptr = SubClass::as_base_ptr(&isrc);
        let res = unsafe {
            bindings::intr_isrc_register(
                isrc_ptr,
                dev.as_ptr(),
                flags,
                c"%s".as_ptr(),
                name.as_c_str(),
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn intr_pic_register(dev: &Device, xref: XRef) -> Result<()> {
        let pic = unsafe { bindings::intr_pic_register(dev.as_ptr(), xref.0 as _) };
        if pic.is_null() {
            Err(ENULLPTR)
        } else {
            // TODO: Return the pic pointer?
            Ok(())
        }
    }

    // This registers a callback but there's currently no way to quiesce/unregister it. This means
    // if a softc is passed as the callback argument, that driver cannot be detached because there's
    // no way to release the refcount of the Ptr that gets passed in.
    pub fn intr_pic_claim_root<T: Refcounted>(
        dev: &Device,
        xref: XRef,
        filter: IrqFilter<T>,
        arg: Ptr<T>,
        root: IntrRoot,
    ) -> Result<()> {
        let xref = xref.0 as isize;
        let filter = unsafe { transmute::<Option<IrqFilter<T>>, intr_irq_filter_t>(Some(filter)) };
        // Use into_raw instead of as_raw to consume the Ptr without releasing the refcount
        let arg_ptr = Ptr::into_raw(arg);

        let res = unsafe {
            bindings::intr_pic_claim_root(
                dev.as_ptr(),
                xref,
                filter,
                arg_ptr.cast::<c_void>(),
                root.0 as u32,
            )
        };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn intr_ipi_pic_register(dev: &Device, priority: u32) -> Result<()> {
        let res = unsafe { bindings::intr_ipi_pic_register(dev.as_ptr(), priority) };
        if res != 0 {
            return Err(ErrCode::from(res));
        }
        Ok(())
    }

    pub fn intr_isrc_dispatch<T>(isrc: &IrqSrc<T>, tf: *mut trapframe) -> c_int {
        let isrc_ptr = SubClass::as_base_ptr(&isrc);
        unsafe { bindings::intr_isrc_dispatch(isrc_ptr, tf) }
    }

    pub fn intr_ipi_dispatch(ipi: u32) {
        unsafe { bindings::intr_ipi_dispatch(ipi) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::define_driver;
    use crate::device::{BusProbe, Device, DeviceIf};
    use crate::ffi::Uninit;
    use crate::tests::DriverManager;

    #[repr(C)]
    #[derive(Debug)]
    pub struct IntcSoftc;
    impl DeviceIf for IntcDriver {
        type Softc = IntcSoftc;
        fn device_probe(dev: &Device) -> Result<BusProbe> {
            if !ofw_bus_is_compatible(dev, c"intr,intc_driver") {
                return Err(ENXIO);
            }
            Ok(BUS_PROBE_DEFAULT)
        }
        fn device_attach(uninit_sc: &Uninit<Self::Softc>) -> Result<()> {
            let sc = uninit_sc.init(IntcSoftc);
            intr_pic_claim_root(
                sc.device(),
                XRef(0),
                IntcDriver::handle_irq,
                sc.acquire_ptr(),
                INTR_ROOT_IRQ,
            )
        }
        fn device_detach(_sc: &Softc<Self::Softc>) -> Result<()> {
            Ok(())
        }
    }

    #[repr(C)]
    #[derive(Debug)]
    pub struct IntcIrqSrc {
        x: u32,
    }

    impl PicIf for IntcDriver {
        type IrqSrcFields = IntcIrqSrc;

        fn pic_setup_intr(
            _sc: &Softc<Self::Softc>,
            isrc: &IrqSrc<Self::IrqSrcFields>,
            _res: Resource,
            _data: MapData,
        ) -> Result<()> {
            println!("called setup intr {isrc:x?}");
            assert_eq!(isrc.x, 0xdeadbeef);
            Ok(())
        }
    }

    impl IntcDriver {
        extern "C" fn handle_irq(sc: &Softc<IntcSoftc>) -> Filter {
            println!("invoked irq handler {sc:x?}");
            FILTER_HANDLED
        }
    }

    define_driver!(
        static intc_driver: IntcDriver = {
            name: c"intc_driver",
        }
        static intc_driver_methods = {
            device_probe: intc_driver_probe,
            device_attach: intc_driver_attach,
            device_detach: intc_driver_detach,
            pic_setup_intr: intc_setup_intr,
        }
    );

    #[test]
    fn run_intc() {
        let mut m = DriverManager::new();
        let dev = m.add_test_device(c"intr,intc_driver").dev;
        m.add_test_driver::<IntcDriver>();
        m.probe_all();
        m.attach_all();
        m.trigger_pic_root(dev);
    }

    #[test]
    fn run_setup_intr() {
        let mut m = DriverManager::new();
        let _dev = m.add_test_device(c"intr,intc_driver").dev;
        m.add_test_driver::<IntcDriver>();
        m.probe_all();
        m.attach_all();
        // SAFETY: The irqsrc is ABI-compatible with SubClass<intr_irqsrc, u32> since the PicIf impl
        // has an IrqSrcFields that is ABI-compatible with a u32.
        unsafe {
            m.setup_intr();
        }
    }
}
