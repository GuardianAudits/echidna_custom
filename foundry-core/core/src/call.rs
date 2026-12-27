//! Our `Call` and Foundry's `BasicTxDetails`, and Foundry's corpus file.

use crate::api::{Call, Compared};
use foundry_evm_fuzz::{BasicTxDetails, CallDetails};
use foundry_shim::edgecov::CmpOperands;

pub fn to_foundry(call: &Call) -> BasicTxDetails {
    BasicTxDetails {
        warp: call.wait_seconds,
        roll: call.wait_blocks,
        sender: call.sender,
        call_details: CallDetails {
            target: call.target,
            calldata: call.calldata.clone(),
            value: call.value,
            gas_price: call.gas_price,
            gas_starvation: None,
        },
    }
}

pub fn from_foundry(tx: &BasicTxDetails) -> Call {
    Call {
        sender: tx.sender,
        target: tx.call_details.target,
        calldata: tx.call_details.calldata.clone(),
        value: tx.call_details.value,
        wait_seconds: tx.warp,
        wait_blocks: tx.roll,
        gas_price: tx.call_details.gas_price,
    }
}

pub fn compared_to_foundry(values: &[Compared]) -> Vec<CmpOperands> {
    let foundry = |cmp: &Compared| CmpOperands {
        op1: cmp.op1,
        op2: cmp.op2,
        pc: cmp.pc,
        address: cmp.address,
        opcode: cmp.opcode,
    };
    values.iter().map(foundry).collect()
}

pub fn to_json(sequence: &[Call]) -> String {
    let transactions = sequence.iter().map(to_foundry).collect::<Vec<_>>();
    serde_json::to_string(&transactions).expect("calls are plain data")
}

pub fn from_json(text: &str) -> Result<Vec<Call>, String> {
    let transactions =
        serde_json::from_str::<Vec<BasicTxDetails>>(text).map_err(|error| error.to_string())?;
    // A run that starves an inner call of gas is one of the parts left out, so such a sequence
    // would do something else here.
    if transactions.iter().any(|tx| tx.call_details.gas_starvation.is_some()) {
        return Err("the sequence limits the gas of an inner call, which is not supported".into());
    }
    Ok(transactions.iter().map(from_foundry).collect())
}
