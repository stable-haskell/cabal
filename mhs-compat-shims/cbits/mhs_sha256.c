/* SHA256 one-shot helper for the MicroHs (MHS) build of cabal-install.
 *
 * See @mhs_sha256.h@ for the linkage contract.
 */

#include "mhs_sha256.h"

#if defined(__APPLE__)
#include <CommonCrypto/CommonDigest.h>
#include <stdint.h>

unsigned char *cabal_sha256(const void *data, size_t len, unsigned char *md)
{
  if (len > UINT32_MAX) {
    return NULL;
  }
  return CC_SHA256(data, (CC_LONG) len, md);
}

#else

#include <openssl/sha.h>

unsigned char *cabal_sha256(const void *data, size_t len, unsigned char *md)
{
  return SHA256((const unsigned char *) data, len, md);
}

#endif
