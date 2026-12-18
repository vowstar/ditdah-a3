# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT

.PHONY: config check rtl verify-sim verify-spike verify-vector verify-platform verify-coherence verify-smp verify-debug verify-formal verify-production verify-signoff clean

config:
	configure-ditdah-a3 --output result/ditdah_a3_config.json

check:
	configure-ditdah-a3 --check

rtl:
	build-ditdah-a3 --top DitDahA3 --no-trace --no-formal-layers --output result/rtl

verify-sim:
	python3 -B test/verify_ooo.py --output result/verify-sim

verify-spike:
	python3 -B test/verify_spike.py --output result/verify-spike

verify-vector:
	python3 -B test/verify_vector.py --output result/verify-vector

verify-platform:
	python3 -B test/verify_platform_boot.py --output result/verify-platform

verify-coherence:
	python3 -B test/coherence_bus/tla_trace_replay.py --output result/verify-coherence/tla
	python3 -B test/coherence_bus/litmus_bus_verify.py --output result/verify-coherence/litmus

verify-smp:
	python3 -B test/verify_smp_cluster.py --output result/verify-smp

verify-debug:
	python3 -B test/verify_debug.py --output result/verify-debug

verify-formal:
	python3 -B test/formal_slang.py --output result/verify-formal

verify-production:
	python3 -B test/check_production.py --output result/verify-production

verify-signoff: config check verify-sim verify-spike verify-vector verify-platform verify-coherence verify-smp verify-debug verify-formal verify-production
	reuse lint

clean:
	rm -rf result
