/* macOS / Apple Silicon build fix for the freetype2-0.2.0 Hackage package.
 *
 * Its bundled gzip header freetype2/src/gzip/ftzconf.h guards the `Byte`
 * typedef with:
 *
 *     #if !defined(MACOS) && !defined(TARGET_OS_MAC)
 *     typedef unsigned char  Byte;
 *     #endif
 *
 * On modern macOS TARGET_OS_MAC is defined (pulled in transitively via
 * <TargetConditionals.h>), so the typedef is skipped -- but the bundled gzip
 * code never includes <MacTypes.h>, which is where it expects `Byte` to come
 * from. Result: "unknown type name 'Byte'".
 *
 * Force-including this header (scoped to the freetype2 package via
 * stack.yaml ghc-options) provides the missing typedef before ftzconf.h is
 * reached. `unsigned char` matches MacTypes.h's `Byte` (UInt8), so even if a
 * later include defines it, the redefinition is identical and harmless.
 */
typedef unsigned char Byte;
