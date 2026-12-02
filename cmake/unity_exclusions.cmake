# Hand-written sources that collide in a unity build, kept out of it.
# Written by build/scripts/check_unity_collisions.py --write; the list
# only shrinks. Fix a collision by naming the helper for what it does or
# by sharing one definition, then remove the file here.
set_source_files_properties(
    "${CMAKE_SOURCE_DIR}/projects/ores.marketdata/service/src/app/set_withdrawal.cpp"
    DIRECTORY "${CMAKE_SOURCE_DIR}/projects/ores.marketdata/service/src"
    PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
set_source_files_properties(
    "${CMAKE_SOURCE_DIR}/projects/ores.marketdata/service/tests/app_published_surface_tests.cpp"
    DIRECTORY "${CMAKE_SOURCE_DIR}/projects/ores.marketdata/service/tests"
    PROPERTIES SKIP_UNITY_BUILD_INCLUSION ON)
