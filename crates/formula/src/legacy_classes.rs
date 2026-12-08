use xlcalc_legacy_tables::legacy_arg_mask::{ArgMask, ARG_MASK};

pub fn entry(name: &str) -> Option<&'static ArgMask> {
    ARG_MASK
        .binary_search_by(|e| e.name.cmp(name))
        .ok()
        .map(|i| &ARG_MASK[i])
}

pub fn arg_mask_of(e: &ArgMask, i: usize) -> u32 {
    let m = e.head.len();
    let p = usize::from(e.period);
    if i < m {
        e.head[i]
    } else {
        e.head[m - p + (i - m) % p]
    }
}

pub fn class_of_arg_mask(g: u32) -> u8 {
    if g & 0x17 == 0 {
        if g & 0x40 != 0 {
            b'A'
        } else if g & 8 != 0 {
            b'Q'
        } else {
            b'V'
        }
    } else if g & 8 != 0 {
        b'R'
    } else {
        b'V'
    }
}

pub fn mask_in(e: &ArgMask, i: usize, argc: usize) -> u32 {
    let g = arg_mask_of(e, i);
    if e.name == "SWITCH" && i % 2 == 1 && i + 1 < argc {
        g & !8
    } else {
        g
    }
}

#[cfg(test)]
pub fn class_of(name: &str, i: usize) -> Option<u8> {
    class_of_n(name, i, usize::MAX)
}

pub fn mask_n(name: &str, i: usize, argc: usize) -> Option<u32> {
    Some(mask_in(entry(name)?, i, argc))
}

pub fn class_of_n(name: &str, i: usize, argc: usize) -> Option<u8> {
    mask_n(name, i, argc).map(class_of_arg_mask)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mask_branches() {
        assert_eq!(class_of_arg_mask(0x1), b'V');
        assert_eq!(class_of_arg_mask(0x9), b'R');
        assert_eq!(class_of_arg_mask(0x8), b'Q');
        assert_eq!(class_of_arg_mask(0x140), b'A');
        assert_eq!(class_of_arg_mask(0x48), b'A');
        assert_eq!(class_of_arg_mask(0x7f), b'R');
        assert_eq!(class_of_arg_mask(0x54), b'V');
    }

    #[test]
    fn per_function() {
        let s = |n: &str, k: usize| -> String {
            (0..k).map(|i| class_of(n, i).unwrap() as char).collect()
        };
        assert_eq!(s("IF", 3), "VRR");
        assert_eq!(s("SUMIF", 3), "QVQ");
        assert_eq!(s("VLOOKUP", 4), "VRRV");
        assert_eq!(s("SUMIFS", 7), "QQVQVQV");
        assert_eq!(s("COUNTIFS", 6), "QVQVQV");
        assert_eq!(s("SORTBY", 6), "AAVAVA");
        assert_eq!(s("AGGREGATE", 6), "VVARQQ");
        assert_eq!(s("SWITCH", 7), "VVRVRVR");

        assert_eq!(class_of_n("SWITCH", 3, 4), Some(b'R'));
        assert_eq!(class_of_n("SWITCH", 3, 5), Some(b'V'));
        assert_eq!(class_of("NOSUCHFN", 0), None);
    }
}
