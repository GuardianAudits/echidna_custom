// Foundry code, changed for this module: see patches/ in foundry-core.
use alloy_primitives::I256;
use evm2::interpreter::op as opcode;
use foundry_shim::edgecov::CmpOperands;

/// Returns the result of a comparison opcode, or `None` for operands logged from other opcodes,
/// such as `SUB`, which symbolic branch targets cannot match.
pub fn comparison_result(cmp: &CmpOperands) -> Option<bool> {
    Some(match cmp.opcode {
        opcode::EQ => cmp.op1 == cmp.op2,
        opcode::LT => cmp.op1 < cmp.op2,
        opcode::GT => cmp.op1 > cmp.op2,
        opcode::SLT => I256::from_raw(cmp.op1) < I256::from_raw(cmp.op2),
        opcode::SGT => I256::from_raw(cmp.op1) > I256::from_raw(cmp.op2),
        opcode::ISZERO => cmp.op1.is_zero(),
        _ => return None,
    })
}
