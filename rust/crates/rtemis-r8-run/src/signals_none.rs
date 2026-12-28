//! The hold of signals on a system without them.

/// Holds no signal, since the system has none that asks this process to end.
#[derive(Debug, Default)]
pub struct SignalHold(());

impl SignalHold {
    /// Holds nothing.
    pub fn new() -> SignalHold {
        SignalHold(())
    }

    /// False.
    pub fn has_arrived(&self) -> bool {
        false
    }
}
