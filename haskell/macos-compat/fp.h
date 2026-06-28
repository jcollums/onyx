/* macOS build shim: old bundled libpng/zlib in fltkhs include the Classic
 * Mac OS <fp.h> header (which no longer exists) when TARGET_OS_MAC is defined.
 * Redirect it to the standard <math.h>. This dir is added to the C include
 * path on macOS via stack-local; nothing else includes <fp.h>.
 */
#include <math.h>
