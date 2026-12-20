project(infra)

set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} -std=c99")

include_directories("Headers" "../Headers" "../Util/Headers" "../Escapes/Headers" "../Engine/Headers" "../Jit/Headers")

set(HEADER_FILES
        Headers/manifest.h Headers/manifestP.h Headers/pkg.h Headers/pkgP.h
        ../Headers/signature.h
        Headers/formexts.h
        ../Util/Headers/signals.h
        ../Engine/Headers/engineOptions.h
        timers.c Headers/timers.h
        Headers/abort.h
        Headers/binCodec.h
        ../Headers/binFormat.h)

set(SOURCE_FILES ${HEADER_FILES} manifest.c
        pkg.c
        signature.c
        timers.c
        abort.c
        binCodec.c
)

add_library(infra ${SOURCE_FILES} ${HEADER_FILES})
