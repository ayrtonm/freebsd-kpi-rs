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

use crate::bindings::driver_t;
use crate::kobj::KobjClass;

pub trait Driver: KobjClass {
    const DRIVER: *mut driver_t;
}

/// Defines a driver
///
/// For example
/// ```
/// define_driver! {
///     static my_driver: MyDriver = {
///         name: c"my_driver",
///     }
///     static my_driver_methods = {
///         device_probe: my_driver_probe defined in C,
///         device_attach: my_driver_attach,
///         device_detach: my_driver_detach,
///     }
/// }
/// ```
/// Defines a basic driver with probe, attach and detach in its method table. You must then have
/// `impl DeviceIf for MyDriver { ... }` and fill out the implementations. As the table states,
/// my_driver_probe is expected to be defined in C. This means the method table will expect that
/// symbol name to be linked in and the `device_probe` in `DeviceIf` will be ignored. This macro's
/// expansion includes unmanged extern "C" functions for the other functions so `my_driver_attach
/// and my_driver_detach must be unique ELF symbols just like in C.
#[macro_export]
macro_rules! define_driver {
    (
        static $driver_sym:ident: $driver_ty:ident = {
            name: $driver_name:expr$(,)?
        }$(;)?
        static $method_table:ident = {
            $($if_fn:ident: $impl_name:ident $(defined in $lang:ident)?,)*
        }$(;)?
        $(inherit from $($base_classes:ident)*,)?
        $(with interfaces from { $($extra_imports:path$(,)?)* })?
    ) => {
        $crate::define_class! {
            static $driver_sym: $driver_ty = {
                name: $driver_name,
                methods: $method_table,
            };
            $(inherit from $($base_classes)*,)*
        }
        $crate::method_table! {
            $driver_sym, $driver_ty,
            static $method_table = {
                $($if_fn: $impl_name $(defined in $lang)*,)*
            };
            $(with interfaces from { $($extra_imports)* };)*
        }

        impl $crate::kobj::KobjLayout for $driver_ty {
            type Layout = $crate::ffi::Softc<<$driver_ty as $crate::device::DeviceIf>::Softc>;
        }

        impl $crate::driver::Driver for $driver_ty {
            const DRIVER: *mut $crate::bindings::driver_t = $driver_sym.0.get();
        }
    };
}
