#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

COMMON_FLAGS=(
  -Icbits
  --bounds-check
  --pointer-check
  --pointer-overflow-check
  --pointer-primitive-check
  --signed-overflow-check
  --unsigned-overflow-check
  --div-by-zero-check
  --undefined-shift-check
  --memory-leak-check
  --malloc-may-fail
  --malloc-fail-null
  --unwinding-assertions
  --slice-formula
)

run_proof() {
  local name="$1"
  local file="$2"
  local entry="$3"
  local unwind="$4"
  shift 4

  echo "==> CBMC proof: ${name} (${entry}, unwind=${unwind})"
  local output
  if ! output=$(cbmc "${COMMON_FLAGS[@]}" --unwind "${unwind}" "$@" \
    cbits/seki_wayland_transport.c "${file}" \
    --function "${entry}" 2>&1); then
    printf '%s\n' "${output}" >&2
    echo "FAIL: CBMC proof ${name} failed" >&2
    exit 1
  fi
  printf '%s\n' "${output}" | grep -E '(^\*\* |^VERIFICATION )'
}

run_proof "send_overflow"            proofs/cbmc/seki_send_overflow_proof.c            seki_send_overflow_harness            4
run_proof "send_message"             proofs/cbmc/seki_send_message_proof.c             seki_send_message_harness             9
run_proof "receive_overflow"         proofs/cbmc/seki_receive_overflow_proof.c         seki_receive_overflow_harness         4
run_proof "receive_lifecycle_cap1"   proofs/cbmc/seki_receive_lifecycle_proof.c        seki_receive_cap1_harness             5 --unwindset seki_receive_message.1:3
run_proof "receive_lifecycle_multi"  proofs/cbmc/seki_receive_lifecycle_proof.c        seki_receive_multi_cmsg_harness       5 --unwindset seki_receive_message.1:3
run_proof "receive_adversarial_cmsg" proofs/cbmc/seki_receive_adversarial_cmsg_proof.c seki_receive_adversarial_cmsg_harness 4

echo "check-cbits-cbmc: all 6 CBMC proofs succeeded"
