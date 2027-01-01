//! The precompiles that hevm does not have. Echidna hands them to hevm, so that it can
//! check and confirm what a worker found that runs its calls here.

use crate::ffi::{Writer, ffi_guard_with, reader};
use evm2::{
    interpreter::GasTracker,
    precompiles::{PrecompileResult, bls12_381, kzg_point_evaluation},
};

fn run(address: u64, input: &[u8], gas: &mut GasTracker) -> Option<PrecompileResult> {
    Some(match address {
        0x0a => kzg_point_evaluation::run(input, gas),
        0x0b => bls12_381::g1_add::run(input, gas),
        0x0c => bls12_381::g1_msm::run(input, gas),
        0x0d => bls12_381::g2_add::run(input, gas),
        0x0e => bls12_381::g2_msm::run(input, gas),
        0x0f => bls12_381::pairing::run(input, gas),
        0x10 => bls12_381::map_fp_to_g1::run(input, gas),
        0x11 => bls12_381::map_fp2_to_g2::run(input, gas),
        _ => return None,
    })
}

/// The cost of a call and its output, no output when it fails. It gets all the gas there
/// is: whether the caller has enough of it is for hevm to say.
fn answer(address: u64, input: &[u8]) -> Option<(u64, Option<Vec<u8>>)> {
    let mut gas = GasTracker::new(u64::MAX);
    let output = run(address, input, &mut gas)?.ok().map(|output| output.bytes().to_vec());
    Some((u64::MAX - gas.remaining(), output))
}

/// Input: the address and the bytes of the call. Answer: 0 for an address that is none of
/// them, or if evm2 broke off; or 1, the cost, and 0 for a failure or 1 and the output.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_precompile(input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let body = || {
        let mut input = unsafe { reader(input, len) };
        let (address, bytes) = (input.u64(), input.bytes());
        let mut out = Writer::default();
        match answer(address, &bytes) {
            None => out.u64(0),
            Some((cost, output)) => {
                out.u64(1);
                out.u64(cost);
                out.u64(output.is_some() as u64);
                if let Some(output) = output {
                    out.bytes(&output);
                }
            }
        }
        out.0
    };
    unsafe { ffi_guard_with(out_len, || vec![0], body) }
}
