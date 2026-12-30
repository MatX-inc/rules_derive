use rules_derive::rules_derive;

macro_rules! NewtypeFrom {
  (
    ($( ($($attr:tt)*) )*)
    $vis:vis struct $name:ident (($ty:ty) ($($generics_bindings:tt)*) ($($generics_inner:tt)*) where ($($generics_where:tt)*)) {
      $variant_name:ident ($variant_style:ident $($qualified_variant:tt)*) {
          // We require the first field to be the main (nonzero-sized) field.
          $main_fieldvis:vis $main_fieldnameident:ident @ $main_fieldname:tt : $main_fieldty:ty,
          $(
              // We allow any number of zero-sized fields.
              $empty_fieldvis:vis $empty_fieldnameident:ident @ $empty_fieldname:tt : $empty_fieldty:ty,
          )*
      }
    }
  ) => {
    ::rules_derive::with_fresh_tyvars! {
      ::rules_derive::with_spans! {
        // We insert an extra `FromType` generic parameter into the impl (renamed
        // via `fresh_tyvar!` if the deriving type already uses that name) and
        // splice the type's own parameters with `$generics_inner` (without `<` `>`).
        // These examples have no lifetime parameters, so we prepend it; if the
        // type had lifetimes, it would have to go after them instead.
        impl <fresh_tyvar!(FromType), $($generics_inner)*>
            ::std::convert::From<fresh_tyvar!(FromType)> for $ty where
          $($generics_where)*
          $main_fieldty: std::convert::From<fresh_tyvar!(FromType)>,
          $(
            spanned!($empty_fieldty => $empty_fieldty: $crate::ZeroSized,)
          )*
        {
          #[inline]
          fn from(value: fresh_tyvar!(FromType)) -> Self {
            $($qualified_variant)* {
              $main_fieldname: ::std::convert::From::from(value),
              $(
                $empty_fieldname: $crate::ZeroSized::ZERO_SIZED_VALUE,
              )*
            }
          }
        }
      }
    }
  }
}

pub trait ZeroSized: Copy {
  const ZERO_SIZED_VALUE: Self;
}

impl<T> ZeroSized for std::marker::PhantomData<T> {
  const ZERO_SIZED_VALUE: Self = std::marker::PhantomData;
}

#[rules_derive(NewtypeFrom)]
struct SimpleNewtype(u64);

#[rules_derive(NewtypeFrom)]
struct NewtypeWithZeroSizedFields(u64, std::marker::PhantomData<u8>);

#[rules_derive(NewtypeFrom)]
struct GenericNewtype<T>(u64, std::marker::PhantomData<T>);

// Collides with `FromType`, so `fresh_tyvar!(FromType)` picks `FromType1`.
#[rules_derive(NewtypeFrom)]
struct CollidingNewtype<FromType>(u64, std::marker::PhantomData<FromType>);

fn main() {
  assert_eq!(1u64, SimpleNewtype::from(1u16).0);
  assert_eq!(1u64, NewtypeWithZeroSizedFields::from(1u16).0);
  assert_eq!(1u64, GenericNewtype::<u64>::from(1u16).0);
  assert_eq!(1u64, CollidingNewtype::<u64>::from(1u16).0);
}
