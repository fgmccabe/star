project(tools)

include_directories("../Headers" "../Infra/Headers")

add_executable(stcodump stcodump.c ../Infra/binCodec.c ../Infra/Headers/binCodec.h ../Headers/binFormat.h ../Headers/ssaOps.h ../Headers/instructions.h)
set_property(TARGET stcodump PROPERTY C_STANDARD 99)
if (UNIX AND NOT APPLE)
  target_link_libraries(stcodump m)
endif ()

install(TARGETS stcodump DESTINATION bin)
