#ifndef RIR_BC_ABLATION_H
#define RIR_BC_ABLATION_H

namespace rir {

// Switches for the ablation study. They select which recordless mechanisms the
// bytecode compiler applies; the interpreter never reads them, so all
// configurations run on the same binary and differ only in the bytecode.
//
// Set once at load time from RECORDLESS_ABLATION, always three characters (the
// size of the environment can shift timings, so it must not vary between
// configurations). A letter enables a mechanism, '-' disables it:
//
//   N  NoRecord     (a disabled use falls through to RecordOnce / RecordAlways)
//   O  RecordOnce   (a disabled use falls through to RecordAlways)
//   I  inner-node elision
//
//   e.g. "NOI" = everything (also the default when unset), "---" = nothing,
//        "N-I" = everything but RecordOnce.
//
// The force record follows the class of the use, so its savings count towards N
// and O. "FFF" isolates them: every type is recorded and only the force records
// that are statically known (FBValue / Infer) are skipped. Those gated on a
// RecordOnce bit cannot be skipped without the type record that owns the bit.
// The skipped force states are not reconstructed, so FFF is for timing only:
// its feedback is incomplete.
struct Ablation {
    bool noRecord;
    bool recordOnce;
    bool innerNodes;
    bool forceOnly;

    static const Ablation config;
};

} // namespace rir

#endif // RIR_BC_ABLATION_H
