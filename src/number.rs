//! Exact numbers: whole numbers of any size, and fractions.

use std::cmp::Ordering;
use std::fmt;
use std::rc::Rc;

use num_bigint::BigInt;
use num_integer::Integer;
use num_rational::BigRational;
use num_traits::{One, Signed, ToPrimitive, Zero};

/// Every value has one form: a whole number that fits is always `Small`.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Number {
    Small(i64),
    Large(Rc<BigRational>),
}

use Number::{Large, Small};

impl Number {
    fn from_ratio(ratio: BigRational) -> Number {
        match ratio.numer().to_i64() {
            Some(small) if ratio.is_integer() => Small(small),
            _ => Large(Rc::new(ratio)),
        }
    }

    fn from_whole(whole: BigInt) -> Number {
        whole.to_i64().map_or_else(|| Large(Rc::new(BigRational::from_integer(whole))), Small)
    }

    fn ratio(&self) -> BigRational {
        match self {
            Small(small) => BigRational::from_integer((*small).into()),
            Large(ratio) => (**ratio).clone(),
        }
    }

    /// Reads `12`, `-3` or `27.5`.
    pub fn parse(text: &str) -> Option<Number> {
        let unsigned = text.strip_prefix('-').unwrap_or(text);
        let (whole, decimals) = unsigned.split_once('.').unwrap_or((unsigned, "0"));
        let digits = |part: &str| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
        if !digits(whole) || !digits(decimals) {
            return None;
        }
        let all: BigInt = format!("{whole}{decimals}").parse().ok()?;
        let number = BigRational::new(all, BigInt::from(10).pow(decimals.len().try_into().ok()?));
        Some(Number::from_ratio(if unsigned.len() < text.len() { -number } else { number }))
    }

    pub fn is_whole(&self) -> bool {
        match self {
            Small(_) => true,
            Large(ratio) => ratio.is_integer(),
        }
    }

    pub fn to_i64(&self) -> Option<i64> {
        match self {
            Small(small) => Some(*small),
            Large(_) => None,
        }
    }

    pub fn is_zero(&self) -> bool {
        matches!(self, Small(0))
    }

    pub fn add(&self, other: &Number) -> Number {
        if let (Small(a), Small(b)) = (self, other)
            && let Some(sum) = a.checked_add(*b)
        {
            return Small(sum);
        }
        Number::from_ratio(self.ratio() + other.ratio())
    }

    pub fn negate(&self) -> Number {
        if let Small(a) = self
            && let Some(negated) = a.checked_neg()
        {
            return Small(negated);
        }
        Number::from_ratio(-self.ratio())
    }

    pub fn subtract(&self, other: &Number) -> Number {
        self.add(&other.negate())
    }

    pub fn multiply(&self, other: &Number) -> Number {
        if let (Small(a), Small(b)) = (self, other)
            && let Some(product) = a.checked_mul(*b)
        {
            return Small(product);
        }
        Number::from_ratio(self.ratio() * other.ratio())
    }

    /// Nothing if `other` is 0.
    pub fn divide(&self, other: &Number) -> Option<Number> {
        (!other.is_zero()).then(|| Number::from_ratio(self.ratio() / other.ratio()))
    }

    /// What is left after dividing. It has the sign of `other`, so `-7 % 3` is 2.
    pub fn remainder(&self, other: &Number) -> Option<Number> {
        if other.is_zero() {
            return None;
        }
        if let (Small(a), Small(b)) = (self, other)
            && *b != -1
        {
            return Some(Small(a.mod_floor(b)));
        }
        let (a, b) = (self.ratio(), other.ratio());
        let times = (&a / &b).floor();
        Some(Number::from_ratio(a - b * times))
    }

    /// The nearest whole number. A half goes away from 0.
    pub fn round(&self) -> Number {
        match self {
            Small(_) => self.clone(),
            Large(ratio) => Number::from_whole(ratio.round().to_integer()),
        }
    }

    pub fn abs(&self) -> Number {
        match self {
            Small(small) if *small >= 0 => self.clone(),
            Large(ratio) if !ratio.is_negative() => self.clone(),
            _ => self.negate(),
        }
    }
}

impl From<usize> for Number {
    fn from(whole: usize) -> Number {
        Number::from_whole(whole.into())
    }
}

impl Ord for Number {
    fn cmp(&self, other: &Number) -> Ordering {
        match (self, other) {
            (Small(a), Small(b)) => a.cmp(b),
            _ => self.ratio().cmp(&other.ratio()),
        }
    }
}

impl PartialOrd for Number {
    fn partial_cmp(&self, other: &Number) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

/// `0.25` if the decimals have an end, and `1/3` otherwise.
impl fmt::Display for Number {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let ratio = match self {
            Small(small) => return write!(f, "{small}"),
            Large(ratio) if ratio.is_integer() => return write!(f, "{}", ratio.numer()),
            Large(ratio) => ratio,
        };
        // The decimals end if only 2 and 5 divide what is below the line.
        let mut rest = ratio.denom().clone();
        let mut places = [0u32; 2];
        for (count, factor) in places.iter_mut().zip([2u8, 5]) {
            while (&rest % factor).is_zero() {
                rest /= factor;
                *count += 1;
            }
        }
        if !rest.is_one() {
            return write!(f, "{}/{}", ratio.numer(), ratio.denom());
        }
        let places = places[0].max(places[1]);
        let scaled = (&**ratio * BigInt::from(10).pow(places)).to_integer();
        let width = places as usize + 1;
        let digits = format!("{:0>width$}", scaled.abs().to_string());
        let (whole, decimals) = digits.split_at(digits.len() - places as usize);
        let sign = if scaled.is_negative() { "-" } else { "" };
        write!(f, "{sign}{whole}.{decimals}")
    }
}
