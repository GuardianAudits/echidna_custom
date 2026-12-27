//! Runs one call with an inspector, for Foundry's own tests of `edge.rs`.
//!
//! In Foundry the helper sits in crates/evm/coverage/src/inspector.rs:100-150 and starts any of its
//! networks. Here it starts a plain machine, so the network in the tests' signatures is only a name.

/// The names the tests import from `foundry_evm_core::evm`.
pub mod evm {
    pub trait FoundryEvmNetwork {}
    pub struct EthEvmNetwork;
    pub struct TempoEvmNetwork;
    impl FoundryEvmNetwork for EthEvmNetwork {}
    impl FoundryEvmNetwork for TempoEvmNetwork {}
    pub type TransactionRequestFor<FEN> = std::marker::PhantomData<FEN>;
}

/// The names the tests import from `crate::inspector::tests`.
pub mod inspector {
    use alloy_primitives::{Address, Bytes, U256};
    use evm2::{
        BaseEvmTypes, Evm, Inspector, Precompiles, SpecId,
        bytecode::Bytecode,
        evm::{AccountInfo, InMemoryDB, env::BlockEnv, registry::TxRegistry},
        interpreter::{Host, Message, MessageInput, MessageKind},
    };

    pub const TARGET: Address = Address::with_last_byte(0xC0);

    /// `if (calldataload(0) == 1) { jump(10) }; stop`, with a `JUMPDEST; STOP` at pc 10.
    pub const BRANCH: &[u8] =
        &[0x60, 0x00, 0x35, 0x60, 0x01, 0x14, 0x60, 0x0a, 0x57, 0x00, 0x5b, 0x00];

    /// Calls `TARGET` running `code` with `input`; gives back whether it succeeded, and the inspector.
    pub fn inspect<FEN: super::evm::FoundryEvmNetwork, I: Inspector<BaseEvmTypes> + 'static>(
        code: &[u8],
        input: U256,
        inspector: I,
    ) -> (bool, I) {
        let code = Bytecode::new_legacy(Bytes::copy_from_slice(code));
        let mut db = InMemoryDB::default();
        db.insert_account_info(&TARGET, AccountInfo::default().with_code(code.clone()));
        let mut evm = Evm::<BaseEvmTypes>::new(
            SpecId::OSAKA,
            BlockEnv::<BaseEvmTypes>::default(),
            TxRegistry::new(),
            db,
            Precompiles::base(SpecId::OSAKA),
        );
        evm.set_inspector(inspector);
        let mut message = Message::<BaseEvmTypes> {
            kind: MessageKind::Call,
            gas_limit: 1_000_000,
            destination: TARGET,
            call_target: TARGET,
            code_address: TARGET,
            caller: Address::with_last_byte(0xCA),
            input: MessageInput::from(Bytes::from(input.to_be_bytes::<32>())),
            code,
            ..Default::default()
        };
        let result = evm.execute_message(&mut message).unwrap();
        (result.stop.is_success(), *evm.clear_inspector_as::<I>().unwrap())
    }
}
