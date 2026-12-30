// Generated `Name1` parameters must satisfy `non_camel_case_types`.
#![deny(non_camel_case_types)]

use rules_derive::with_fresh_tyvars;

macro_rules! first {
  ($id:ident $($rest:tt)*) => {
    stringify!($id)
  };
}

macro_rules! fresh {
  ($name:ident $(, $($ctx:tt)*)?) => {
    with_fresh_tyvars! { first!(fresh_tyvar!($name) $($($ctx)*)?) }
  };
}

#[test]
fn picks_first_unused_name() {
  assert_eq!(fresh!(T), "T");
  assert_eq!(fresh!(T, T1), "T");
  assert_eq!(fresh!(T, T T1 T3), "T2");
  assert_eq!(fresh!(T, (T[T1 { r#T2 }])), "T3");
  assert_eq!(fresh!(T, 'T: loop {} const T1: u8 = 0;), "T2");
  assert_eq!(fresh!(r#type), "r#type");
  assert_eq!(fresh!(r#type, r#type), "type1");
  assert_eq!(fresh!(T, r#T), "T1");
}

#[test]
fn supports_multiple_distinct_tyvars_and_repeated_uses() {
  assert_eq!(
    with_fresh_tyvars! { stringify!(fresh_tyvar!(A) fresh_tyvar!(B) fresh_tyvar!(A)) },
    "A B A"
  );
  // Claimed in source order: `A` takes `A1`, so sibling `A1` gets `A11`.
  assert_eq!(
    with_fresh_tyvars! { stringify!(fresh_tyvar!(A) fresh_tyvar!(A1) fresh_tyvar!(A) A) },
    "A1 A11 A1 A"
  );
  // Overlapping suffix space: `T` + `11` and `T1` + `1` stay distinct.
  assert_eq!(
    with_fresh_tyvars! {
      stringify!(fresh_tyvar!(T) fresh_tyvar!(T1) fresh_tyvar!(T) T T1 T2 T3 T4 T5 T6 T7 T8 T9 T10)
    },
    "T11 T12 T11 T T1 T2 T3 T4 T5 T6 T7 T8 T9 T10"
  );
}

#[test]
#[allow(non_snake_case)]
fn inspects_opaque_captures_and_preserves_hygiene() {
  macro_rules! check_ty {
    ($ty:ty) => {
      fresh!(T, $ty)
    };
  }
  assert_eq!(check_ty!(Option<(T, T1)>), "T2");

  // Forward a `$ty:ty` (invisible group) inside the marker itself.
  macro_rules! forward_marker_ty {
    ($name:ty, $($ctx:tt)*) => {
      with_fresh_tyvars! { first!(fresh_tyvar!($name) $($ctx)*) }
    };
  }
  assert_eq!(forward_marker_ty!(T, T), "T1");

  macro_rules! check_expr {
    ($v:expr) => {
      with_fresh_tyvars! { (stringify!(fresh_tyvar!(T)), $v) }
    };
  }
  let T = 37;
  let T1 = 5;
  assert_eq!(check_expr!(T + T1), ("T2", 42));
}

#[test]
fn avoids_body_collisions_and_nests_with_with_spans() {
  type T = u32;
  type T1 = u16;
  struct Unit;
  trait Marker<X> {
    fn marker_name(&self) -> &'static str;
  }

  with_fresh_tyvars! {
    ::rules_derive::with_spans! {
      impl<fresh_tyvar!(T)> Marker<fresh_tyvar!(T)> for Unit
      where
        spanned!(Unit => fresh_tyvar!(T): Default,)
      {
        fn marker_name(&self) -> &'static str {
          let _: (T, T1) = (0, 0);
          stringify!(fresh_tyvar!(T))
        }
      }
    }
  }
  assert_eq!(<Unit as Marker<String>>::marker_name(&Unit), "T2");

  // Reverse nesting order with a colliding parameter and `spanned!` bound.
  ::rules_derive::with_spans! {
    with_fresh_tyvars! {
      fn id<fresh_tyvar!(T)>(x: fresh_tyvar!(T)) -> fresh_tyvar!(T)
      where
        spanned!(x => fresh_tyvar!(T): Copy,)
      {
        let _: (T, T1) = (0, 0);
        x
      }
    }
  }
  assert_eq!(id(42u32), 42);
}
