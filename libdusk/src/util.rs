// Thank you, Hagen von Eitzen: https://math.stackexchange.com/a/291494
pub fn nearest_multiple_of_16(val: i32) -> i32 { ((val - 1) | 15) + 1 }
pub fn nearest_multiple_of_8(val: i32) -> i32 { ((val - 1) | 7) + 1 }
