/* SPDX-License-Identifier: Apache-2.0 */
/*
 * UmbraVOX configuration of mlkem-native (decision T13, TODO M36E.8).
 *
 * mlkem/src/common.h includes this file by name when MLK_CONFIG_FILE is not
 * defined; UmbraVox.cabal puts this directory on the include path.  Every
 * option not set here keeps mlkem-native's default.
 *
 *   - ML-KEM-768 only, one parameter set, no multilevel build.
 *   - Portable C only: no native arithmetic or FIPS 202 backend is enabled,
 *     so no assembly, no intrinsics and no CPU dispatch (decision T09's one
 *     code path; checked by scripts/check-isa-baseline.sh).
 *   - Serial FIPS 202 only, mapped onto HACL*'s portable Keccak
 *     (fips202_hacl.h): no second Keccak enters the runtime.
 *   - No randomized API: the client passes the coins (d, z, m), drawn by
 *     UmbraVox.Crypto.Random; mlkem-native never reads randomness itself.
 */
#ifndef UMBRAVOX_MLKEM_NATIVE_CONFIG_H
#define UMBRAVOX_MLKEM_NATIVE_CONFIG_H

#define MLK_CONFIG_PARAMETER_SET 768
#define MLK_CONFIG_NAMESPACE_PREFIX UMBRAVOX_MLKEM768

#define MLK_CONFIG_SERIAL_FIPS202_ONLY
#define MLK_CONFIG_FIPS202_CUSTOM_HEADER "../../integration/umbravox/fips202_hacl.h"

#define MLK_CONFIG_NO_RANDOMIZED_API

#endif /* UMBRAVOX_MLKEM_NATIVE_CONFIG_H */
