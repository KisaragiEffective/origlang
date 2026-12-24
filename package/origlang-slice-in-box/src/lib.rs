#![no_std]

extern crate alloc;

use alloc::{boxed::Box, vec::Vec};

pub type BoxedSlice<I> = Box<[I]>;

pub fn create_initialized_boxed_slice<I>(
    len: usize,
    create_element: impl FnMut(usize) -> I,
) -> BoxedSlice<I> {
    (0..len).map(create_element).collect::<Vec<_>>().into_boxed_slice()
}

pub fn try_create_initialized_boxed_slice<I, E>(
    len: usize,
    create_element: impl FnMut(usize) -> Result<I, E>,
) -> Result<BoxedSlice<I>, E> {
    (0..len)
        .map(create_element)
        .collect::<Result<Vec<_>, E>>()
        .map(Vec::into_boxed_slice)
}

#[cfg(test)]
mod tests {
    extern crate std;

    use super::*;
    use core::cell::Cell;
    use std::panic::{catch_unwind, AssertUnwindSafe};

    struct DropCounter<'a>(&'a Cell<usize>);

    impl Drop for DropCounter<'_> {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 1);
        }
    }

    #[test]
    fn drops_initialized_elements_on_error() {
        let dropped = Cell::new(0);
        let result = try_create_initialized_boxed_slice(4, |i| {
            if i == 2 {
                return Err(i);
            }
            assert!(i < 2);
            Ok(DropCounter(&dropped))
        });
        assert!(matches!(result, Err(2)));
        assert_eq!(dropped.get(), 2);
    }

    #[test]
    #[cfg_attr(origlang_cranelift, ignore = "CI's Cranelift build cannot unwind panics")]
    fn drops_initialized_elements_on_panic() {
        let dropped = Cell::new(0);
        let result = catch_unwind(AssertUnwindSafe(|| {
            create_initialized_boxed_slice(4, |i| {
                assert!(i < 2, "initializer failed");
                DropCounter(&dropped)
            })
        }));
        assert!(result.is_err());
        assert_eq!(dropped.get(), 2);

        dropped.set(0);
        let result = catch_unwind(AssertUnwindSafe(|| {
            try_create_initialized_boxed_slice(4, |i| {
                assert!(i < 2, "initializer failed");
                Ok::<_, ()>(DropCounter(&dropped))
            })
        }));
        assert!(result.is_err());
        assert_eq!(dropped.get(), 2);
    }
}
