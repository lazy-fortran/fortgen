# fo lint over generated Fortran kernels: any finding fails.
# -DFO=fo executable, -DDIR=scratch project, -DFILES=a|b|c generated sources.
file(REMOVE_RECURSE "${DIR}")
file(MAKE_DIRECTORY "${DIR}/src")
file(WRITE "${DIR}/fpm.toml" "name = \"generated_lint\"\n")
string(REPLACE "|" ";" files "${FILES}")
foreach(f IN LISTS files)
    file(COPY "${f}" DESTINATION "${DIR}/src")
endforeach()
execute_process(COMMAND "${FO}" lint --all WORKING_DIRECTORY "${DIR}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out MATCHES "no issues found")
    message(FATAL_ERROR "fo lint reports findings in generated kernels:\n${out}${err}")
endif()
