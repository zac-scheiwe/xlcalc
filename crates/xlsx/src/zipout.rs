use rayon::prelude::*;

const CHUNK: usize = 512 * 1024;

const LEVEL: u32 = 6;

struct Packed {
    crc: crc32fast::Hasher,
    data: Vec<u8>,
}

fn deflate_chunk(chunk: &[u8], last: bool) -> Result<Packed, String> {
    use flate2::{Compress, Compression, FlushCompress, Status};
    let mut c = Compress::new(Compression::new(LEVEL), false);

    let mut data = Vec::with_capacity(chunk.len() + chunk.len() / 8 + 1024);
    let flush = if last {
        FlushCompress::Finish
    } else {
        FlushCompress::Sync
    };
    loop {
        let used = usize::try_from(c.total_in()).map_err(|e| e.to_string())?;
        let status = c
            .compress_vec(&chunk[used..], &mut data, flush)
            .map_err(|e| e.to_string())?;
        let used = usize::try_from(c.total_in()).map_err(|e| e.to_string())?;

        if status == Status::StreamEnd || (used == chunk.len() && data.len() < data.capacity()) {
            break;
        }
        data.reserve(4096);
    }
    let mut crc = crc32fast::Hasher::new();
    crc.update(chunk);
    Ok(Packed { crc, data })
}

pub(crate) fn write_zip(parts: &[(&str, &[u8])]) -> Result<Option<Vec<u8>>, String> {
    if parts.len() >= 0xffff || parts.iter().any(|(_, b)| b.len() >= 0x4000_0000) {
        return Ok(None);
    }

    let mut jobs: Vec<(usize, &[u8], bool)> = Vec::new();
    for (i, (_, bytes)) in parts.iter().enumerate() {
        if bytes.is_empty() {
            jobs.push((i, bytes, true));
            continue;
        }
        let n = bytes.len().div_ceil(CHUNK);
        for (k, chunk) in bytes.chunks(CHUNK).enumerate() {
            jobs.push((i, chunk, k + 1 == n));
        }
    }
    let packed: Vec<Packed> = jobs
        .par_iter()
        .map(|&(_, chunk, last)| deflate_chunk(chunk, last))
        .collect::<Result<_, _>>()?;

    let mut out: Vec<u8> = Vec::new();
    let mut central: Vec<u8> = Vec::new();
    let mut at = 0;
    for (i, (name, bytes)) in parts.iter().enumerate() {
        let mine = packed
            .iter()
            .zip(&jobs)
            .skip(at)
            .take_while(|(_, j)| j.0 == i)
            .map(|(p, _)| p)
            .collect::<Vec<_>>();
        at += mine.len();
        let mut crc = crc32fast::Hasher::new();
        let mut size = 0u64;
        for p in &mine {
            crc.combine(&p.crc);
            size += p.data.len() as u64;
        }
        let crc = crc.finalize();
        let offset = out.len();
        if offset >= 0x7fff_ffff || size >= 0x4000_0000 {
            return Ok(None);
        }
        let flags: u16 = if name.is_ascii() { 0 } else { 1 << 11 };

        out.extend_from_slice(&0x0403_4b50u32.to_le_bytes());
        out.extend_from_slice(&20u16.to_le_bytes());
        out.extend_from_slice(&flags.to_le_bytes());
        out.extend_from_slice(&8u16.to_le_bytes());
        out.extend_from_slice(&0u16.to_le_bytes());
        out.extend_from_slice(&0x0021u16.to_le_bytes());
        out.extend_from_slice(&crc.to_le_bytes());
        out.extend_from_slice(&(size as u32).to_le_bytes());
        out.extend_from_slice(&(bytes.len() as u32).to_le_bytes());
        out.extend_from_slice(&(name.len() as u16).to_le_bytes());
        out.extend_from_slice(&0u16.to_le_bytes());
        out.extend_from_slice(name.as_bytes());
        for p in &mine {
            out.extend_from_slice(&p.data);
        }

        central.extend_from_slice(&0x0201_4b50u32.to_le_bytes());
        central.extend_from_slice(&20u16.to_le_bytes());
        central.extend_from_slice(&20u16.to_le_bytes());
        central.extend_from_slice(&flags.to_le_bytes());
        central.extend_from_slice(&8u16.to_le_bytes());
        central.extend_from_slice(&0u16.to_le_bytes());
        central.extend_from_slice(&0x0021u16.to_le_bytes());
        central.extend_from_slice(&crc.to_le_bytes());
        central.extend_from_slice(&(size as u32).to_le_bytes());
        central.extend_from_slice(&(bytes.len() as u32).to_le_bytes());
        central.extend_from_slice(&(name.len() as u16).to_le_bytes());
        central.extend_from_slice(&[0; 8]);
        central.extend_from_slice(&0u32.to_le_bytes());
        central.extend_from_slice(&(offset as u32).to_le_bytes());
        central.extend_from_slice(name.as_bytes());
    }
    let dir_at = out.len();
    if dir_at + central.len() >= 0x7fff_ffff {
        return Ok(None);
    }
    out.extend_from_slice(&central);
    out.extend_from_slice(&0x0605_4b50u32.to_le_bytes());
    out.extend_from_slice(&[0; 4]);
    out.extend_from_slice(&(parts.len() as u16).to_le_bytes());
    out.extend_from_slice(&(parts.len() as u16).to_le_bytes());
    out.extend_from_slice(&(central.len() as u32).to_le_bytes());
    out.extend_from_slice(&(dir_at as u32).to_le_bytes());
    out.extend_from_slice(&0u16.to_le_bytes());
    Ok(Some(out))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Read;

    #[test]
    fn round_trips_through_a_reader() {
        let big: Vec<u8> = (0..3_000_000u32)
            .flat_map(|i| format!("<c r=\"A{}\"><v>{}</v></c>", i, i * 7 % 1013).into_bytes())
            .collect();
        let parts: Vec<(&str, &[u8])> = vec![
            ("[Content_Types].xml", b"<Types/>"),
            ("xl/empty.xml", b""),
            ("xl/worksheets/sheet1.xml", &big),
            ("xl/\u{e9}.xml", b"x"),
            ("xl/exact.xml", &big[..CHUNK * 2]),
        ];
        let zip = write_zip(&parts).unwrap().unwrap();
        let again = write_zip(&parts).unwrap().unwrap();
        assert_eq!(zip, again);
        let mut a = zip::ZipArchive::new(std::io::Cursor::new(zip)).unwrap();
        assert_eq!(a.len(), parts.len());
        for (i, (name, bytes)) in parts.iter().enumerate() {
            let mut f = a.by_index(i).unwrap();
            assert_eq!(f.name().unwrap(), *name);
            let mut got = Vec::new();
            f.read_to_end(&mut got).unwrap();
            assert!(got == *bytes, "{name}");
        }
    }
}
