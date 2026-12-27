use super::*;

/// The 64 bytes of the block `lane` of [`chacha8()`], as hexadecimal digits.
fn bytes(of: &[[u32; LANES]; 16], lane: usize) -> String {
    let words = of.iter().flat_map(|word| word[lane].to_le_bytes());
    words.map(|b| format!("{b:02x}")).collect()
}

/// The first block is the published vector of ChaCha8 for a key and a nonce of zeros
/// (`draft-strombergson-chacha-test-vectors`, TC1, 256 bits).
#[test]
fn the_blocks_are_those_of_chacha_with_8_rounds() {
    let blocks = chacha8(&[0; 8], 0);
    assert_eq!(
        bytes(&blocks, 0),
        "3e00ef2f895f40d67f5bb8e81f09a5a12c840ec3ce9a7f3b181be188ef711a1e\
         984ce172b9216f419f445367456d5619314a42a3da86b001387bfdb80e0cfe42"
    );
    assert_eq!(
        bytes(&blocks, 1),
        "d2aefa0deaa5c151bf0adb6c01f2a5adc0fd581259f9a2aadcf20f8fd566a26b\
         5032ec38bbc5da98ee0c6f568b872a65a08abf251deb21bb4b56e5d8821e68aa"
    );
    // The counter has 64 bits: the block 2^32 is another than the block 0.
    let across = chacha8(&[0; 8], (1 << 32) - 1);
    assert_eq!(
        bytes(&across, 1),
        "1ccc59a06308e05be9d29e7288f166c58f2ee06003047710cbfdb7359da916e8\
         43980f2c3bf39df2a3e1f451ba18c37f986ff783075484265819602305557dcd"
    );
}

#[test]
fn a_score_depends_on_the_seed_and_the_row_alone() {
    let want = [
        (0, 0xae96_5594_50c4_0f77),
        (1, 0xc45d_b6c1_e685_fbdc),
        (8, 0x2d02_73ab_1b1b_3a14),
        (63, 0x9cfa_971c_d66e_8d5e),
        (64, 0xe9e8_2d92_95d9_e667),
        (1_000, 0xfec2_9a96_1599_2d1e),
    ];
    let mut scores = RowScores::new(6);
    // In another order, and one row twice.
    for (row, score) in want.iter().chain(want.iter().rev()) {
        assert_eq!(scores.of(*row), *score, "{row}");
    }
    assert_ne!(RowScores::new(7).of(0), want[0].1);
}
