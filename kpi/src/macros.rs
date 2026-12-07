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

#[macro_export]
macro_rules! gen_enum {
    ($(#[$($meta:meta)*])* $pub:vis enum $enum:ident { $($macro_name:ident$(,)?)* }) => {
        $(#[$($meta)*])*
        #[allow(non_camel_case_types)]
        $pub enum $enum {
            $($macro_name = $crate::bindings::$macro_name as _,)*
        }
    };
}

// new_ty must have the form `struct Foo(repr_ty)`
#[macro_export]
macro_rules! gen_newtype {
    ($new_ty:ident as $repr_ty:ty, $($macro_name:ident$(,)?)*) => {
        $(pub const $macro_name: $new_ty = $new_ty($crate::bindings::$macro_name as $repr_ty);)*
    };
}
// new_ty must have the same form as gen_newtype parameter
#[macro_export]
macro_rules! gen_bitflag_ops {
    ($new_ty:ident) => {
        impl core::ops::BitOr<$new_ty> for $new_ty {
            type Output = $new_ty;
        
            fn bitor(self, rhs: $new_ty) -> $new_ty {
                Self(self.0 | rhs.0)
            }
        }

        impl $new_ty {
            pub fn contains(&self, flag: $new_ty) -> bool {
                self.0 & flag.0 != 0
            }
        }
    }
}

/// Accesses the base class in a [`SubClass`][crate::ffi::SubClass] using C-like syntax.
///
/// Use `base!(&my_subclass->some_base_field)` to get the address of `some_base_field` in
/// `my_subclass`.
///
/// Use `let base_field_value = unsafe { base!(my_subclass->some_base_field) };` to read
/// `some_base_field` in `my_subclass`.
///
/// Use `unsafe { base!(my_subclass->some_base_field) = base_field_value };` to write to
/// `some_base_field` in `my_subclass`.
///
/// # Safety
///
/// The caller must ensure that reads or writes using this macro are synchronized with other code
/// which accesses those fields. In general this means each fields may have either any number of
/// concurrent readers or one writer. Any other combination requires a lock on the field, atomic
/// accesses or any other form of implicit synchronization. These rules are needed to avoid data
/// races when modifying any fields and are language-agnostic.
#[macro_export]
macro_rules! base {
    (& $sub:ident) => {
        {
            use $crate::ffi::SubClass;
            let subclass: &SubClass<_, _> = &$sub;
            SubClass::as_base_ptr(subclass)
        }
    };
    (& $sub:ident -> $field:ident) => {
        {
            let base_ptr = $crate::ffi::SubClass::as_base_ptr(&$sub);
            let field_ptr = unsafe { &raw const (*base_ptr).$field };
            field_ptr.cast_mut()
        }
    };

    ($sub:ident -> $field:ident) => {
        {
            let field_ptr = $crate::base!(&$sub->$field);
            *field_ptr
        }
    };
}

#[macro_export]
macro_rules! define_pinned_struct {
    (
        $(#[$attr:meta])*
        $vis:vis struct $name:ident {
            $($(#[$field_attr:meta])* $field_vis:vis $field_name:ident : $field_ty:ty),* $(,)?
        }
    ) => {
        $(#[$attr])*
        $vis struct $name {
            $($(#[$field_attr])* $field_vis $field_name : $field_ty,)*
        }
        const _: () = {
            use core::pin::Pin;

            // TODO: This incredibly ugly hack basically does `impl !Unpin for $name {}` but without
            // the currently unstable negative_impls feature. That should replace this as soon as
            // its available on stable.
            pub struct NotUnpinWrapper<'_a, T>(core::marker::PhantomData<&'_a ()>, T);
            // This works by putting a PhantomPinned value in NotUnpinWrapper<T> meaning that the
            // former can never be Unpin. As a result the where clause on $name's Unpin can also
            // never be true. The 'a generic is needed because otherwise the compiler checks it once
            // and immediately aborts the compilation because it's a trivially false bound.
            impl<'_a> Unpin for $name where NotUnpinWrapper<'_a, core::marker::PhantomPinned>: Unpin {}

            pub struct FieldProjHelper<'_a> {
                $(pub $field_name: Pin<&'_a $field_ty>,)*
            }
            impl $crate::ffi::PinProject for $name {
                type ProjHelper<'_a> = FieldProjHelper<'_a>;
                fn project<'_a>(self: Pin<&'_a Self>) -> FieldProjHelper<'_a> {
                    let Self { $($field_name,)* } = Pin::get_ref(self);
                    unsafe {
                        FieldProjHelper {
                            $($field_name: Pin::new_unchecked($field_name),)*
                        }
                    }
                }
            }
            impl $crate::ffi::NoDropImpl for $name {}
        };
    };
}

#[macro_export]
macro_rules! define_wrapper_type {
    ($wrapper_name:ident, $original_type:ident) => {
        #[repr(C)]
        pub struct $wrapper_name(
            core::cell::UnsafeCell<core::mem::MaybeUninit<$crate::bindings::$original_type>>,
        );

        impl $wrapper_name {
            pub fn as_ptr(&self) -> *mut $crate::bindings::$original_type {
                self.0.get().cast::<$crate::bindings::$original_type>()
            }
        }

        impl<'a> $crate::kobj::AsRustType<'a, &'a $wrapper_name>
            for *mut $crate::bindings::$original_type
        {
            unsafe fn as_rust_type(&self) -> &$wrapper_name {
                let ptr = *self;
                unsafe { ptr.cast::<$wrapper_name>().as_ref().unwrap() }
            }
        }
    };
}

#[macro_export]
macro_rules! define_getter {
    ($field_name:ident, $field_ty:ty) => {
        pub fn $field_name(&self) -> $field_ty {
            unsafe { (*self.as_ptr()).$field_name }
        }
    };
    ($field_name:ident, force into $res_ty:ty) => {
        pub fn $field_name(&self) -> $res_ty {
            let value = unsafe { (*self.as_ptr()).$field_name };
            value.try_into().unwrap()
        }
    };
}

#[macro_export]
macro_rules! define_pod_struct {
    (
        $(#[$attr:meta])*
        $vis:vis struct $name:ident {
            $($(#[$field_attr:meta])* $field_vis:vis $field:ident : $field_ty:ty),*$(,)?
        }
    ) => {
        $(#[$attr])*
        #[repr(C)]
        #[derive(Clone, Copy)]
        $vis struct $name {
            $($(#[$field_attr])* $field_vis $field: $field_ty),*
        }
        const _: () = {
            $($crate::collections::assert_is_pod::<$field_ty>();)*
            use core::mem::size_of;
            assert!(
                size_of::<$name>() == 0 $(+ size_of::<$field_ty>())*,
                concat!(stringify!($name), " has implicit padding"),
            );
        };

        unsafe impl $crate::collections::Pod for $name {}
    };
}
