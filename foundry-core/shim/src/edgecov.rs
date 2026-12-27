use alloy_primitives::{Address, U256};

/// Maximum number of unique comparison sites tracked per call for CmpLog-style feedback.
pub const MAX_CMP_LOG_SITES: usize = 1024;

/// Maximum number of comparison operand pairs tracked per site. This matches the downstream loop
/// detection threshold so a hot loop can be classified without filling the whole log.
pub const MAX_CMP_OBSERVATIONS_PER_SITE: u8 = 8;

/// A comparison operand pair captured during execution.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct CmpOperands {
    /// First operand of the comparison.
    pub op1: U256,
    /// Second operand of the comparison.
    pub op2: U256,
    /// Program counter where the comparison occurred, or its site ID for a `CMPLOG` probe.
    pub pc: usize,
    /// Contract address where the comparison occurred.
    pub address: Address,
    /// EVM opcode that performed the comparison.
    pub opcode: u8,
}

/// One instrumented edge hit during a call: its ID and AFL-style hit counter.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct InstrumentedEdgeHit {
    /// Compiler-assigned edge ID.
    pub id: u32,
    /// Hit counter; never zero once the edge was hit (it saturates back to 1 on overflow).
    pub count: u8,
}
