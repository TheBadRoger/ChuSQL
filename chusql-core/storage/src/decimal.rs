use serde_json::Number;
use std::io;

// 按已校验的 DECIMAL 参数舍入 JSON 数值，避免整数转浮点及二进制缩放。

/// 去掉无效零，统一普通数字和指数形式
fn parts(number: &Number) -> io::Result<(bool, Vec<u8>, i64)> {
    let text = number.as_str();
    let unsigned = text.trim_start_matches('-');
    let (mantissa, exponent) = match unsigned.split_once(['e', 'E']) {
        Some((mantissa, exponent)) => {
            (mantissa, exponent.parse::<i32>().map_err(io::Error::other)?)
        }
        None => (unsigned, 0),
    };
    let fractional = mantissa.split_once('.').map_or(0, |(_, tail)| tail.len());
    let mut digits: Vec<u8> = mantissa
        .bytes()
        .filter(|digit| *digit != b'.')
        .skip_while(|&b| b == b'0')
        .collect();
    if digits.is_empty() {
        return Ok((false, vec![b'0'], 0));
    }
    let mut shift = i64::from(exponent) - fractional as i64;
    while digits.last() == Some(&b'0') {
        digits.pop();
        shift += 1;
    }
    Ok((text.starts_with('-'), digits, shift))
}

/// 仅为精确的整值生成旧版整数索引键
pub(crate) fn integer(number: &Number) -> Option<i64> {
    if let Some(n) = number.as_i64() {
        return Some(n);
    }
    let (negative, digits, shift) = parts(number).ok()?;
    if shift < 0 || digits.len() as i64 + shift > 19 {
        return None;
    }
    let magnitude =
        std::str::from_utf8(&digits).ok()?.parse::<i128>().ok()? * 10_i128.pow(shift as u32);
    i64::try_from(if negative { -magnitude } else { magnitude }).ok()
}

/// 非整值唯一锁保留全部数位，长度与整数键区分
pub(crate) fn lock_key(number: &Number) -> Option<Vec<u8>> {
    let (negative, mut digits, shift) = parts(number).ok()?;
    digits.push(u8::from(negative));
    digits.extend_from_slice(&shift.to_be_bytes());
    Some(digits)
}

/// 十进制半值取偶，精度检查早于 JSON 重编码
pub(crate) fn normalize(number: &Number, precision: usize, scale: usize) -> io::Result<Number> {
    let magnitude = number
        .as_u64()
        .or_else(|| number.as_i64().map(i64::unsigned_abs));
    if let Some(magnitude) = magnitude {
        let integer_digits = precision - scale;
        if integer_digits < 20 && magnitude >= 10_u64.pow(integer_digits as u32) {
            return Err(io::Error::other("decimal value exceeds precision"));
        }
        return Ok(number.clone());
    }
    let (negative, mut digits, exponent) = parts(number)?;
    if digits == b"0" {
        return Ok(Number::from(0));
    }
    let shift = exponent + scale as i64;
    if shift >= 0 {
        if digits.len() as i64 + shift > precision as i64 {
            return Err(io::Error::other("decimal value exceeds precision"));
        }
        digits.resize(digits.len() + shift as usize, b'0');
    } else {
        let discarded = (-shift) as usize;
        let kept = digits.len().saturating_sub(discarded);
        let round_up = discarded <= digits.len()
            && (digits[kept] > b'5'
                || (digits[kept] == b'5'
                    && (digits[kept + 1..].iter().any(|digit| *digit != b'0')
                        || (kept > 0 && (digits[kept - 1] - b'0') % 2 == 1))));
        digits.truncate(kept);
        if round_up {
            let mut carry = true;
            for digit in digits.iter_mut().rev() {
                if *digit < b'9' {
                    *digit += 1;
                    carry = false;
                    break;
                }
                *digit = b'0';
            }
            if carry {
                digits.insert(0, b'1');
            }
        }
        if digits.is_empty() {
            digits.push(b'0');
        }
    }
    if digits.len() > precision {
        return Err(io::Error::other("decimal value exceeds precision"));
    }
    if digits.len() <= scale {
        let mut padded = vec![b'0'; scale + 1 - digits.len()];
        padded.extend(digits);
        digits = padded;
    }
    let mut result = String::from_utf8(digits).map_err(io::Error::other)?;
    if scale > 0 {
        result.insert(result.len() - scale, '.');
        result.truncate(result.trim_end_matches('0').trim_end_matches('.').len());
    }
    if negative && result != "0" {
        result.insert(0, '-');
    }
    result.parse().map_err(io::Error::other)
}

#[cfg(test)]
mod tests {
    use super::normalize;
    use serde_json::Number;

    // 验证十进制半值、整数边界与极端缩放。

    /// 十进制半值取偶不受二进制乘法影响
    #[test]
    fn decimal_half_even_and_precision() {
        for (input, expected) in [
            (0.545, 0.54),
            (0.555, 0.56),
            (-0.545, -0.54),
            (-0.555, -0.56),
        ] {
            let number = Number::from_f64(input).unwrap();
            assert_eq!(
                normalize(&number, 4, 2).unwrap(),
                Number::from_f64(expected).unwrap()
            );
        }
        for input in [99.995, -99.995, 100.0] {
            assert!(normalize(&Number::from_f64(input).unwrap(), 4, 2).is_err());
        }
    }

    /// 大数相邻分值不共享锁，也不误命中整数索引
    #[test]
    fn exact_decimal_keys_and_wide_rounding() {
        let a = "9007199254740993.125".parse().unwrap();
        let b = "9007199254740993.126".parse().unwrap();
        let same = "90071992547409931250e-4".parse().unwrap();
        assert_eq!(super::lock_key(&a), super::lock_key(&same));
        assert_ne!(super::lock_key(&a), super::lock_key(&b));
        assert_eq!(super::integer(&a), None);
        assert_eq!(
            super::integer(&"42.000000000000000001".parse().unwrap()),
            None
        );
        assert_eq!(super::integer(&"42.00".parse().unwrap()), Some(42));
        assert_eq!(
            normalize(&a, 18, 2).unwrap().to_string(),
            "9007199254740993.12"
        );
        assert_eq!(
            normalize(&b, 18, 2).unwrap().to_string(),
            "9007199254740993.13"
        );
        let wide = "123456789012345678901234567890.123456789";
        assert_eq!(
            normalize(&wide.parse().unwrap(), 39, 9)
                .unwrap()
                .to_string(),
            wide
        );
    }

    /// 大整数在补小数位后保持原始数值
    #[test]
    fn preserves_integer_bits_and_extreme_scales() {
        for value in [9_007_199_254_740_993_i64, i64::MIN, i64::MAX] {
            assert_eq!(
                normalize(&Number::from(value), 21, 2).unwrap(),
                Number::from(value)
            );
        }
        assert_eq!(
            normalize(&Number::from(u64::MAX), 22, 2).unwrap(),
            Number::from(u64::MAX)
        );
        assert!(normalize(&Number::from(100), 2, 0).is_err());
        assert!(normalize(&Number::from(-100), 4, 2).is_err());
        assert!(normalize(&Number::from(1), 2, 2).is_err());
        assert_eq!(normalize(&Number::from(0), 2, 2).unwrap(), Number::from(0));
        let large_float = normalize(&Number::from_f64(1.23e19).unwrap(), 23, 2).unwrap();
        assert_eq!(large_float.as_f64(), Some(1.23e19));
        assert_eq!(
            normalize(&Number::from_f64(0.0001).unwrap(), 2, 2).unwrap(),
            Number::from(0)
        );
        assert_eq!(
            normalize(&Number::from_f64(1e-308).unwrap(), 308, 308)
                .unwrap()
                .as_f64(),
            Some(1e-308)
        );
    }
}
