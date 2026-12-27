cmake_minimum_required(VERSION 3.22)

project(fortgen LANGUAGES Fortran)

include(GNUInstallDirs)

set(CMAKE_Fortran_STANDARD 2018)
set(CMAKE_Fortran_STANDARD_REQUIRED ON)
set(CMAKE_Fortran_MODULE_DIRECTORY ${PROJECT_BINARY_DIR}/include)

set(FORTGEN_IS_STANDALONE OFF)
if(CMAKE_PROJECT_NAME STREQUAL PROJECT_NAME)
    set(FORTGEN_IS_STANDALONE ON)
endif()
option(FORTGEN_BUILD_TESTING "Build FortGen tests" ${FORTGEN_IS_STANDALONE})
option(FORTGEN_BUILD_CUDA_TESTING "Build the opt-in CUDA device oracle" OFF)
option(FORTGEN_BUILD_METAL_TESTING "Build the opt-in Metal device oracle" OFF)
if(FORTGEN_BUILD_CUDA_TESTING AND NOT FORTGEN_BUILD_TESTING)
    message(FATAL_ERROR "FORTGEN_BUILD_CUDA_TESTING requires FORTGEN_BUILD_TESTING")
endif()
if(FORTGEN_BUILD_METAL_TESTING AND NOT FORTGEN_BUILD_TESTING)
    message(FATAL_ERROR "FORTGEN_BUILD_METAL_TESTING requires FORTGEN_BUILD_TESTING")
endif()

add_subdirectory(runtime)

add_library(fortgen)
target_link_libraries(fortgen PUBLIC fortgen_runtime)
add_library(fortgen::fortgen ALIAS fortgen)
target_sources(fortgen PRIVATE
    src/fortgen_expr_ir.f90
    src/fortgen_string.f90
    src/fortgen_buffer.f90
    src/fortgen_layout.f90
    src/fortgen_batch_layout.f90
    src/fortgen_banner.f90
    src/fortgen_names.f90
    src/fortgen_mnemonic.f90
    src/fortgen_precision_emit.f90
    src/fortgen_kernel_target.f90
    src/fortgen_kernel_ir.f90
    src/fortgen_functions.f90
    src/fortgen_tensor_emit.f90
    src/fortgen_derivative_set.f90
    src/fortgen_horner_emit.f90
    src/fortgen_lagrange_emit.f90
    src/fortgen_kernel_emit.f90
    src/fortgen_ir_text.f90
    src/fortgen_tile_kernel.f90
    src/fortgen_program_parse.f90
    src/fortgen_program_ir.f90
    src/fortgen_program_flatten.f90
    src/fortgen_program_optimize.f90
    src/fortgen_program_emit.f90
)
# A trampoline marks the shared library for an executable stack, which Linux may refuse.
target_compile_options(fortgen PRIVATE
    $<$<COMPILE_LANG_AND_ID:Fortran,GNU>:-Werror=trampolines>)
target_include_directories(fortgen PUBLIC
    $<BUILD_INTERFACE:${CMAKE_Fortran_MODULE_DIRECTORY}>
    $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>)

add_executable(fortgen-codegen app/fortgen_codegen.f90)
target_link_libraries(fortgen-codegen PRIVATE fortgen)
add_executable(fortgen-tile app/fortgen_tile.f90)
target_link_libraries(fortgen-tile PRIVATE fortgen)

if(FORTGEN_BUILD_TESTING)
    enable_testing()
    find_package(OpenMP REQUIRED COMPONENTS Fortran)
    # GCC builds with an offload compiler installed (Debian 12's gcc 12 with
    # nvptx) also compile declare-target kernels for the device, and the link
    # fails without the device libm. The tests check host behaviour.
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        include(CheckFortranCompilerFlag)
        check_fortran_compiler_flag(-foffload=disable FORTGEN_HAVE_FOFFLOAD_DISABLE)
        if(FORTGEN_HAVE_FOFFLOAD_DISABLE)
            add_compile_options($<$<COMPILE_LANGUAGE:Fortran>:-foffload=disable>)
            add_link_options($<$<LINK_LANGUAGE:Fortran>:-foffload=disable>)
        endif()
    endif()
    add_executable(test_mixed_real test/test_mixed_real.f90)
    target_link_libraries(test_mixed_real PRIVATE fortgen)
    add_test(NAME mixed_real COMMAND test_mixed_real)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.f90
        COMMAND $<TARGET_FILE:test_mixed_real>
            ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.f90
        DEPENDS test_mixed_real VERBATIM)
    configure_file(test/test_mixed_compiled.f90.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_mixed_compiled.f90 COPYONLY)
    add_executable(test_mixed_compiled
        ${CMAKE_CURRENT_BINARY_DIR}/test_mixed_compiled.f90
        ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.f90)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(test_mixed_compiled PRIVATE
            -fno-fast-math -ffp-contract=off)
    endif()
    add_test(NAME mixed_compiled COMMAND test_mixed_compiled)
    add_executable(test_typed_scalar test/test_typed_scalar.f90)
    target_link_libraries(test_typed_scalar PRIVATE fortgen)
    add_test(NAME typed_scalar COMMAND test_typed_scalar)
    enable_language(CXX)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metal
        COMMAND $<TARGET_FILE:test_typed_scalar>
            ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metal
        DEPENDS test_typed_scalar VERBATIM)
    configure_file(test/test_typed_host.cpp.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_typed_host.cpp COPYONLY)
    add_executable(test_typed_host ${CMAKE_CURRENT_BINARY_DIR}/test_typed_host.cpp
        ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.cuh)
    target_include_directories(test_typed_host PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
    target_compile_features(test_typed_host PRIVATE cxx_std_17)
    if(CMAKE_CXX_COMPILER_ID MATCHES "Clang|GNU")
        target_compile_options(test_typed_host PRIVATE
            -fsanitize=undefined,float-cast-overflow -fno-sanitize-recover=all
            -fno-fast-math -ffp-contract=off)
        target_link_options(test_typed_host PRIVATE
            -fsanitize=undefined,float-cast-overflow)
    endif()
    add_test(NAME typed_host COMMAND test_typed_host)
    configure_file(test/test_mixed_host.cpp.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_mixed_host.cpp COPYONLY)
    add_executable(test_mixed_host ${CMAKE_CURRENT_BINARY_DIR}/test_mixed_host.cpp
        ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.cuh)
    target_include_directories(test_mixed_host PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
    target_compile_features(test_mixed_host PRIVATE cxx_std_17)
    if(CMAKE_CXX_COMPILER_ID MATCHES "Clang|GNU")
        target_compile_options(test_mixed_host PRIVATE
            -fsanitize=undefined,float-cast-overflow -fno-sanitize-recover=all
            -fno-fast-math -ffp-contract=off)
        target_link_options(test_mixed_host PRIVATE
            -fsanitize=undefined,float-cast-overflow)
    endif()
    add_test(NAME mixed_host COMMAND test_mixed_host)
    add_executable(test_kernel_ir test/test_kernel_ir.f90)
    target_link_libraries(test_kernel_ir PRIVATE fortgen)
    add_test(NAME kernel_ir COMMAND test_kernel_ir)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortran
            ${CMAKE_CURRENT_SOURCE_DIR}/test/behavior_kernel.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.f90
        DEPENDS fortgen-codegen test/behavior_kernel.fgir
        VERBATIM)
    configure_file(test/test_compiled_kernel.f90.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_compiled_kernel.f90 COPYONLY)
    add_executable(test_compiled_kernel
        ${CMAKE_CURRENT_BINARY_DIR}/test_compiled_kernel.f90
        ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.f90)
    target_link_libraries(test_compiled_kernel PRIVATE OpenMP::OpenMP_Fortran)
    add_test(NAME compiled_kernel COMMAND test_compiled_kernel)
    # The kernel program itself, compiled as Fortran, is the reference for its lanes and
    # for its device source, which the C++ compiler of the host builds.
    add_executable(generate_steps test/program/generate_steps.f90)
    target_link_libraries(generate_steps PRIVATE fortgen)
    set(steps_dir ${CMAKE_CURRENT_BINARY_DIR}/steps)
    file(MAKE_DIRECTORY ${steps_dir})
    set(steps_files ${steps_dir}/steps_types.inc ${steps_dir}/steps_lanes.inc
        ${steps_dir}/steps_device.h)
    add_custom_command(
        OUTPUT ${steps_files}
        COMMAND generate_steps ${CMAKE_CURRENT_SOURCE_DIR}/test/program/steps.f90
            ${steps_dir}
        DEPENDS generate_steps ${CMAKE_CURRENT_SOURCE_DIR}/test/program/steps.f90
        VERBATIM)
    # Templates, because other build tools compile every source below test/.
    configure_file(test/program/test_steps.f90.in ${steps_dir}/test_steps.f90 COPYONLY)
    configure_file(test/program/steps_host.cpp.in ${steps_dir}/steps_host.cpp COPYONLY)
    add_executable(test_steps test/program/bspline_reference.f90
        test/program/steps.f90 ${steps_dir}/test_steps.f90
        ${steps_dir}/steps_host.cpp ${steps_files})
    set_source_files_properties(${steps_dir}/test_steps.f90 ${steps_dir}/steps_host.cpp
        PROPERTIES OBJECT_DEPENDS "${steps_files}")
    target_include_directories(test_steps PRIVATE ${steps_dir})
    target_compile_features(test_steps PRIVATE cxx_std_17)
    set_target_properties(test_steps PROPERTIES LINKER_LANGUAGE Fortran)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(test_steps PRIVATE
            $<$<COMPILE_LANGUAGE:Fortran>:-fcheck=all -fopenmp-simd>
            -fno-fast-math -ffp-contract=off)
    endif()
    add_test(NAME program_steps COMMAND test_steps)
    add_executable(test_tile_kernel test/test_tile_kernel.f90)
    target_link_libraries(test_tile_kernel PRIVATE fortgen)
    add_test(NAME tile_kernel COMMAND test_tile_kernel)
    # Emitted tile kernels run against a direct sum; assembly kernels only on
    # their architecture, and skipped (77) where the CPU lacks the extension.
    include(CheckLanguage)
    check_language(C)
    if(CMAKE_C_COMPILER)
        enable_language(C)
        configure_file(test/tile_kernel_check.c.in
            ${CMAKE_CURRENT_BINARY_DIR}/tile_kernel_check.c COPYONLY)
        function(fortgen_tile_test isa mr nr unroll needs)
            set(mode "${ARGV5}")
            string(REPLACE "," "_" suffix "${mode}")
            set(name tile_${isa}_${mr}x${nr}_u${unroll}${suffix})
            set(out ${CMAKE_CURRENT_BINARY_DIR}/${name}.c)
            add_custom_command(OUTPUT ${out}
                COMMAND $<TARGET_FILE:fortgen-tile> ${isa} ${mr} ${nr} ${unroll} 256 ${name} ${out} ${mode}
                DEPENDS fortgen-tile VERBATIM)
            add_executable(test_${name} ${CMAKE_CURRENT_BINARY_DIR}/tile_kernel_check.c ${out})
            set(defs TILE_NAME=${name} TILE_MR=${mr} TILE_NR=${nr} ${needs})
            if(mode MATCHES "update_c")
                list(APPEND defs TILE_UPDATE_C)
            endif()
            if(mode MATCHES "a_strided")
                list(APPEND defs TILE_A_STRIDED)
            endif()
            if(mode MATCHES "b_strided")
                list(APPEND defs TILE_B_STRIDED)
            endif()
            if(mode MATCHES "trsm")
                list(APPEND defs TILE_TRSM)
            endif()
            target_compile_definitions(test_${name} PRIVATE ${defs})
            find_library(FORTGEN_LIBM m)
            if(FORTGEN_LIBM)
                target_link_libraries(test_${name} PRIVATE ${FORTGEN_LIBM})
            endif()
            add_test(NAME ${name} COMMAND test_${name})
            set_tests_properties(${name} PROPERTIES SKIP_RETURN_CODE 77)
        endfunction()
        if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$" AND NOT WIN32)
            fortgen_tile_test(x86_64_avx2_fma 8 6 4 TILE_NEEDS_AVX2)
            fortgen_tile_test(x86_64_avx2_fma 12 4 3 TILE_NEEDS_AVX2)
            fortgen_tile_test(x86_64_avx512 24 8 4 TILE_NEEDS_AVX512)
            fortgen_tile_test(x86_64_avx512 8 24 2 TILE_NEEDS_AVX512)
            fortgen_tile_test(x86_64_avx2_fma 8 6 4 TILE_NEEDS_AVX2 update_c)
            fortgen_tile_test(x86_64_avx512 24 8 4 TILE_NEEDS_AVX512 update_c)
            fortgen_tile_test(x86_64_avx2_fma 8 6 4 TILE_NEEDS_AVX2 update_c,a_strided)
            fortgen_tile_test(x86_64_avx2_fma 8 6 3 TILE_NEEDS_AVX2 update_c,a_strided)
            fortgen_tile_test(x86_64_avx512 24 8 4 TILE_NEEDS_AVX512 update_c,a_strided)
            fortgen_tile_test(x86_64_avx2_fma 8 6 4 TILE_NEEDS_AVX2 update_c,b_strided)
            fortgen_tile_test(x86_64_avx2_fma 8 6 3 TILE_NEEDS_AVX2 update_c,b_strided)
            fortgen_tile_test(x86_64_avx512 24 8 4 TILE_NEEDS_AVX512 update_c,b_strided)
            fortgen_tile_test(x86_64_avx512 8 9 2 TILE_NEEDS_AVX512 update_c,b_strided)
            fortgen_tile_test(x86_64_avx2_fma 8 6 4 TILE_NEEDS_AVX2 trsm)
            fortgen_tile_test(x86_64_avx2_fma 4 6 3 TILE_NEEDS_AVX2 trsm)
            fortgen_tile_test(x86_64_avx2_fma 12 4 4 TILE_NEEDS_AVX2 trsm)
        elseif(CMAKE_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64|ARM64)$" AND NOT WIN32)
            fortgen_tile_test(aarch64_neon 8 6 4 "")
            fortgen_tile_test(aarch64_neon 12 4 3 "")
            fortgen_tile_test(aarch64_neon 8 6 4 "" update_c)
            fortgen_tile_test(aarch64_neon 8 6 4 "" update_c,a_strided)
            fortgen_tile_test(aarch64_neon 8 6 4 "" update_c,b_strided)
            fortgen_tile_test(aarch64_neon 8 6 3 "" update_c,b_strided)
            if(APPLE)
                fortgen_tile_test(aarch64_amx 32 16 2 TILE_NEEDS_AMX)
                fortgen_tile_test(aarch64_amx 32 16 2 TILE_NEEDS_AMX update_c)
                fortgen_tile_test(aarch64_amx 32 16 1 TILE_NEEDS_AMX update_c,a_strided)
                fortgen_tile_test(aarch64_amx 24 16 2 TILE_NEEDS_AMX update_c)
                fortgen_tile_test(aarch64_amx 8 8 4 TILE_NEEDS_AMX update_c,a_strided)
            endif()
        endif()
        # WebAssembly kernels, built with emscripten and run under node
        find_program(FORTGEN_EMCC emcc)
        find_program(FORTGEN_NODE node)
        if(FORTGEN_EMCC AND FORTGEN_NODE)
            function(fortgen_wasm_tile_test mr nr unroll)
                set(mode "${ARGV3}")
                string(REPLACE "," "_" suffix "${mode}")
                set(name tile_wasm32_simd128_${mr}x${nr}_u${unroll}${suffix})
                set(out ${CMAKE_CURRENT_BINARY_DIR}/${name}.c)
                set(js ${CMAKE_CURRENT_BINARY_DIR}/${name}.js)
                set(defs -DTILE_NAME=${name} -DTILE_MR=${mr} -DTILE_NR=${nr})
                if(mode MATCHES "update_c")
                    list(APPEND defs -DTILE_UPDATE_C)
                endif()
                if(mode MATCHES "a_strided")
                    list(APPEND defs -DTILE_A_STRIDED)
                endif()
                if(mode MATCHES "b_strided")
                    list(APPEND defs -DTILE_B_STRIDED)
                endif()
                add_custom_command(OUTPUT ${out}
                    COMMAND $<TARGET_FILE:fortgen-tile> wasm32_simd128 ${mr} ${nr} ${unroll} 0 ${name} ${out} ${mode}
                    DEPENDS fortgen-tile VERBATIM)
                add_custom_command(OUTPUT ${js}
                    COMMAND ${FORTGEN_EMCC} -O2 -msimd128 ${defs} -sENVIRONMENT=node -sSINGLE_FILE -o ${js}
                        -x c ${CMAKE_CURRENT_BINARY_DIR}/tile_kernel_check.c ${out}
                    DEPENDS ${out} VERBATIM)
                add_custom_target(build_${name} ALL DEPENDS ${js})
                add_test(NAME ${name} COMMAND ${FORTGEN_NODE} ${js})
            endfunction()
            fortgen_wasm_tile_test(8 4 4)
            fortgen_wasm_tile_test(8 4 3)
            fortgen_wasm_tile_test(4 6 4 update_c)
            fortgen_wasm_tile_test(8 4 4 update_c)
            fortgen_wasm_tile_test(8 4 3 update_c,a_strided)
            fortgen_wasm_tile_test(8 4 4 update_c,b_strided)
            fortgen_wasm_tile_test(2 9 2 update_c,b_strided)
        endif()
    endif()
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortran
            ${CMAKE_CURRENT_SOURCE_DIR}/test/reciprocal_kernel.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.f90
        COMMAND ${CMAKE_COMMAND} -E compare_files
            ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.f90
            ${CMAKE_CURRENT_SOURCE_DIR}/test/reciprocal_kernel.f90
        DEPENDS fortgen-codegen test/reciprocal_kernel.fgir
            test/reciprocal_kernel.f90
        VERBATIM)
    add_executable(test_reciprocal_kernel test/test_reciprocal_kernel.f90
        ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.f90)
    add_test(NAME reciprocal_kernel COMMAND test_reciprocal_kernel)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/linewrap_kernel.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortran
            ${CMAKE_CURRENT_SOURCE_DIR}/test/linewrap_kernel.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/linewrap_kernel.f90
        COMMAND ${CMAKE_COMMAND} -E compare_files
            ${CMAKE_CURRENT_BINARY_DIR}/linewrap_kernel.f90
            ${CMAKE_CURRENT_SOURCE_DIR}/test/linewrap_kernel.f90
        DEPENDS fortgen-codegen test/linewrap_kernel.fgir
            test/linewrap_kernel.f90
        VERBATIM)
    add_executable(test_linewrap_kernel test/test_linewrap_kernel.f90
        ${CMAKE_CURRENT_BINARY_DIR}/linewrap_kernel.f90)
    target_link_libraries(test_linewrap_kernel PRIVATE fortgen)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(test_linewrap_kernel PRIVATE
            -ffree-line-length-132 -Werror=line-truncation)
    endif()
    add_test(NAME linewrap_kernel COMMAND test_linewrap_kernel)
    add_executable(generate_temporary_name_fixture
        test/generate_temporary_name_fixture.f90)
    target_link_libraries(generate_temporary_name_fixture PRIVATE fortgen)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/temporary_name_kernel.f90
        COMMAND $<TARGET_FILE:generate_temporary_name_fixture>
            ${CMAKE_CURRENT_BINARY_DIR}/temporary_name_kernel.f90
        COMMAND ${CMAKE_COMMAND} -E compare_files
            ${CMAKE_CURRENT_BINARY_DIR}/temporary_name_kernel.f90
            ${CMAKE_CURRENT_SOURCE_DIR}/test/temporary_name_kernel.f90
        DEPENDS generate_temporary_name_fixture
            test/temporary_name_kernel.f90
        VERBATIM)
    add_executable(test_temporary_names test/test_temporary_names.f90
        ${CMAKE_CURRENT_BINARY_DIR}/temporary_name_kernel.f90)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(test_temporary_names PRIVATE
            -std=f2018 -ffree-line-length-132 -Werror=line-truncation)
    endif()
    add_test(NAME temporary_name_validation COMMAND generate_temporary_name_fixture
        ${CMAKE_CURRENT_BINARY_DIR}/temporary_names_checked.f90)
    add_test(NAME temporary_names COMMAND test_temporary_names)
    add_executable(test_python_emitter test/test_python_emitter.f90)
    target_link_libraries(test_python_emitter PRIVATE fortgen)
    add_test(NAME python_emitter COMMAND test_python_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test/python_kernel.fgir)
    add_executable(test_batch_emitter test/test_batch_emitter.f90)
    target_link_libraries(test_batch_emitter PRIVATE fortgen)
    add_test(NAME batch_emitter COMMAND test_batch_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test/batch_kernel.fgir
        ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_roundtrip.fgir)
    foreach(form fortran fortran-batch)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_${form}.f90
            COMMAND $<TARGET_FILE:fortgen-codegen> ${form}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/batch_kernel.fgir
                ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_${form}.f90
            DEPENDS fortgen-codegen test/batch_kernel.fgir VERBATIM)
    endforeach()
    set(BATCH_N 65)
    configure_file(test/test_batch_compiled.f90.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_batch_compiled.f90 @ONLY)
    add_executable(test_batch_compiled
        ${CMAKE_CURRENT_BINARY_DIR}/test_batch_compiled.f90
        ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_fortran.f90
        ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_fortran-batch.f90)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        # Bitwise equality with the scalar leaf needs the same contraction and
        # the scalar sin and exp: the vector ones of glibc differ in the last bit.
        target_compile_options(test_batch_compiled PRIVATE -ffp-contract=off
            -fno-tree-vectorize)
    endif()
    add_test(NAME batch_compiled COMMAND test_batch_compiled)
    # The threaded batch over several blocks of rows on several threads.
    add_executable(generate_threaded_batch test/generate_threaded_batch.f90)
    target_link_libraries(generate_threaded_batch PRIVATE fortgen)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_threaded.f90
        COMMAND generate_threaded_batch ${CMAKE_CURRENT_SOURCE_DIR}/test/batch_kernel.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_threaded.f90
        DEPENDS generate_threaded_batch test/batch_kernel.fgir VERBATIM)
    set(BATCH_N 2500)
    configure_file(test/test_batch_compiled.f90.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_batch_threaded.f90 @ONLY)
    add_executable(test_batch_threaded
        ${CMAKE_CURRENT_BINARY_DIR}/test_batch_threaded.f90
        ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_fortran.f90
        ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_threaded.f90)
    target_link_libraries(test_batch_threaded PRIVATE OpenMP::OpenMP_Fortran)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(test_batch_threaded PRIVATE -ffp-contract=off
            -fno-tree-vectorize)
    endif()
    add_test(NAME batch_threaded COMMAND test_batch_threaded)
    set_tests_properties(batch_threaded PROPERTIES ENVIRONMENT OMP_NUM_THREADS=4)
    # Generated kernels pass fo lint without findings.
    find_program(FO_EXECUTABLE fo)
    if(FO_EXECUTABLE)
        set(generated_lint_files
            ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.f90
            ${CMAKE_CURRENT_BINARY_DIR}/linewrap_kernel.f90
            ${CMAKE_CURRENT_BINARY_DIR}/temporary_name_kernel.f90
            ${CMAKE_CURRENT_BINARY_DIR}/precision_family.f90
            ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.f90
            ${CMAKE_CURRENT_BINARY_DIR}/mixed_correction.f90
            ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_fortran.f90
            ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_fortran-batch.f90
            ${CMAKE_CURRENT_BINARY_DIR}/batch_kernel_threaded.f90
            ${CMAKE_CURRENT_BINARY_DIR}/warp_grad_rule.f90
            ${CMAKE_CURRENT_BINARY_DIR}/horner/horner_kernels.f90
            ${CMAKE_CURRENT_BINARY_DIR}/lagrange/lagrange_kernels.f90
            ${CMAKE_CURRENT_BINARY_DIR}/tensor_3_8_1_1_64.f90
            ${CMAKE_CURRENT_BINARY_DIR}/tensor_2_4_0_0_32.f90)
        string(REPLACE ";" "|" generated_lint_arg "${generated_lint_files}")
        add_test(NAME generated_lint COMMAND ${CMAKE_COMMAND}
            -DFO=${FO_EXECUTABLE} -DDIR=${CMAKE_CURRENT_BINARY_DIR}/generated_lint
            -DFILES=${generated_lint_arg}
            -P ${CMAKE_CURRENT_SOURCE_DIR}/cmake/lint_generated.cmake)
    endif()
    add_executable(test_jax_emitter test/test_jax_emitter.f90)
    target_link_libraries(test_jax_emitter PRIVATE fortgen)
    add_test(NAME jax_emitter COMMAND test_jax_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test/python_kernel.fgir)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/warp_grad.f90
            ${CMAKE_CURRENT_BINARY_DIR}/warp_grad_rule.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortran
            ${CMAKE_CURRENT_SOURCE_DIR}/test/warp_grad.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/warp_grad.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortad-rule
            ${CMAKE_CURRENT_SOURCE_DIR}/test/warp_grad.fgir
            ${CMAKE_CURRENT_SOURCE_DIR}/test/warp_grad_jvp.fgir
            ${CMAKE_CURRENT_SOURCE_DIR}/test/warp_grad_vjp.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/warp_grad_rule.f90
        DEPENDS fortgen-codegen test/warp_grad.fgir test/warp_grad_jvp.fgir
            test/warp_grad_vjp.fgir VERBATIM)
    add_executable(test_fortad_rule test/test_fortad_rule.f90
        ${CMAKE_CURRENT_BINARY_DIR}/warp_grad.f90
        ${CMAKE_CURRENT_BINARY_DIR}/warp_grad_rule.f90)
    add_test(NAME fortad_rule COMMAND test_fortad_rule)
    add_executable(test_warp_emitter test/test_warp_emitter.f90)
    target_link_libraries(test_warp_emitter PRIVATE fortgen)
    add_test(NAME warp_emitter COMMAND test_warp_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test)
    add_executable(test_metal_emitter test/test_metal_emitter.f90)
    target_link_libraries(test_metal_emitter PRIVATE fortgen)
    add_test(NAME metal_emitter COMMAND test_metal_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test/metal_kernel.fgir)
    add_executable(test_select_emitter test/test_select_emitter.f90)
    target_link_libraries(test_select_emitter PRIVATE fortgen)
    add_test(NAME select_emitter COMMAND test_select_emitter
        ${CMAKE_CURRENT_SOURCE_DIR}/test/select_kernel.fgir)
    add_custom_command(
        OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.f90
        COMMAND $<TARGET_FILE:fortgen-codegen> fortran
            ${CMAKE_CURRENT_SOURCE_DIR}/test/select_kernel.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.f90
        DEPENDS fortgen-codegen test/select_kernel.fgir
        VERBATIM)
    configure_file(test/test_select_compiled.f90.in
        ${CMAKE_CURRENT_BINARY_DIR}/test_select_compiled.f90 COPYONLY)
    add_executable(test_select_compiled
        ${CMAKE_CURRENT_BINARY_DIR}/test_select_compiled.f90
        ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.f90)
    add_test(NAME select_compiled COMMAND test_select_compiled)
    find_package(Python3 COMPONENTS Interpreter)
    if(Python3_Interpreter_FOUND)
        add_test(NAME python_kernel
            COMMAND ${Python3_EXECUTABLE}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/test_python_kernel.py
                $<TARGET_FILE:fortgen-codegen>
                ${CMAKE_CURRENT_SOURCE_DIR}/test/python_kernel.fgir)
        set_tests_properties(python_kernel PROPERTIES SKIP_RETURN_CODE 77)
        add_test(NAME python_select
            COMMAND ${Python3_EXECUTABLE}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/test_python_select.py
                $<TARGET_FILE:fortgen-codegen>
                ${CMAKE_CURRENT_SOURCE_DIR}/test/select_kernel.fgir)
        set_tests_properties(python_select PROPERTIES SKIP_RETURN_CODE 77)
        add_test(NAME jax_kernel
            COMMAND ${Python3_EXECUTABLE}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/test_jax_kernel.py
                $<TARGET_FILE:fortgen-codegen> ${CMAKE_CURRENT_SOURCE_DIR}/test)
        set_tests_properties(jax_kernel PROPERTIES SKIP_RETURN_CODE 77)
        add_test(NAME warp_kernel
            COMMAND ${Python3_EXECUTABLE}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/test_warp_kernel.py
                $<TARGET_FILE:fortgen-codegen> ${CMAKE_CURRENT_SOURCE_DIR}/test)
        set_tests_properties(warp_kernel PROPERTIES SKIP_RETURN_CODE 77)
        add_test(NAME torch_kernel
            COMMAND ${Python3_EXECUTABLE}
                ${CMAKE_CURRENT_SOURCE_DIR}/test/test_torch_kernel.py
                $<TARGET_FILE:fortgen-codegen> ${CMAKE_CURRENT_SOURCE_DIR}/test)
        set_tests_properties(torch_kernel PROPERTIES SKIP_RETURN_CODE 77)
    endif()
    foreach(precision real64 real32 mixed)
        configure_file(test/device/batch.fgir.in
            ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.fgir @ONLY)
        add_test(NAME cuda_batch_emit_${precision} COMMAND fortgen-codegen cuda-batch
            ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/batch_emit_${precision}.cuh)
    endforeach()
    if(FORTGEN_BUILD_CUDA_TESTING)
        if(NOT CMAKE_CUDA_ARCHITECTURES)
            message(FATAL_ERROR "Set an explicit CMAKE_CUDA_ARCHITECTURES list")
        endif()
        enable_language(CUDA)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.cuh
            COMMAND $<TARGET_FILE:fortgen-codegen> cuda
                ${CMAKE_CURRENT_SOURCE_DIR}/test/device/fixture.fgir
                ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.cuh
            DEPENDS fortgen-codegen test/device/fixture.fgir
            VERBATIM)
        add_executable(test_cuda_kernel
            test/device/test_cuda_kernel.cu
            ${CMAKE_CURRENT_BINARY_DIR}/behavior_kernel.cuh)
        target_include_directories(test_cuda_kernel PRIVATE
            ${CMAKE_CURRENT_BINARY_DIR})
        set_target_properties(test_cuda_kernel PROPERTIES
            CUDA_STANDARD 17 CUDA_STANDARD_REQUIRED ON)
        add_test(NAME cuda_kernel COMMAND test_cuda_kernel)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.cuh
            COMMAND $<TARGET_FILE:fortgen-codegen> cuda
                ${CMAKE_CURRENT_SOURCE_DIR}/test/select_kernel.fgir
                ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.cuh
            DEPENDS fortgen-codegen test/select_kernel.fgir
            VERBATIM)
        add_executable(test_cuda_select
            test/device/test_cuda_select.cu
            ${CMAKE_CURRENT_BINARY_DIR}/select_kernel.cuh)
        target_include_directories(test_cuda_select PRIVATE
            ${CMAKE_CURRENT_BINARY_DIR})
        set_target_properties(test_cuda_select PROPERTIES
            CUDA_STANDARD 17 CUDA_STANDARD_REQUIRED ON)
        add_test(NAME cuda_select COMMAND test_cuda_select)
        foreach(precision real64 real32 mixed)
            configure_file(test/device/batch.fgir.in
                ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.fgir @ONLY)
            add_custom_command(
                OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.cuh
                COMMAND $<TARGET_FILE:fortgen-codegen> cuda-batch
                    ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.fgir
                    ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.cuh
                DEPENDS fortgen-codegen
                    ${CMAKE_CURRENT_BINARY_DIR}/batch_${precision}.fgir VERBATIM)
        endforeach()
        foreach(batch_name n i inputs outputs)
            file(READ ${CMAKE_CURRENT_BINARY_DIR}/batch_real64.fgir batch_fixture)
            string(REPLACE "kernel batch_real64" "kernel ${batch_name}"
                batch_fixture "${batch_fixture}")
            file(WRITE ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.fgir
                "${batch_fixture}")
            add_custom_command(OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.cuh
                COMMAND $<TARGET_FILE:fortgen-codegen> cuda-batch
                    ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.fgir
                    ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.cuh
                DEPENDS fortgen-codegen ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.fgir
                VERBATIM)
            list(APPEND batch_name_headers
                ${CMAKE_CURRENT_BINARY_DIR}/batch_${batch_name}.cuh)
        endforeach()
        add_executable(test_cuda_batch test/device/test_cuda_batch.cu
            ${batch_name_headers}
            ${CMAKE_CURRENT_BINARY_DIR}/batch_real64.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/batch_real32.cuh
            ${CMAKE_CURRENT_BINARY_DIR}/batch_mixed.cuh)
        target_include_directories(test_cuda_batch PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
        set_target_properties(test_cuda_batch PROPERTIES
            CUDA_STANDARD 17 CUDA_STANDARD_REQUIRED ON)
        add_test(NAME cuda_batch COMMAND test_cuda_batch)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.cuh
            COMMAND $<TARGET_FILE:fortgen-codegen> cuda
                ${CMAKE_CURRENT_SOURCE_DIR}/test/reciprocal_kernel.fgir
                ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.cuh
            DEPENDS fortgen-codegen test/reciprocal_kernel.fgir
            VERBATIM)
        add_executable(test_cuda_reciprocal test/device/test_cuda_reciprocal.cu
            ${CMAKE_CURRENT_BINARY_DIR}/reciprocal_kernel.cuh)
        target_include_directories(test_cuda_reciprocal PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
        set_target_properties(test_cuda_reciprocal PROPERTIES
            CUDA_STANDARD 17 CUDA_STANDARD_REQUIRED ON)
        add_test(NAME cuda_reciprocal COMMAND test_cuda_reciprocal)
    endif()
endif()

# Opt-in Metal device oracle. Missing prerequisites skip the gate; a wrong
# value, a failed Metal compile or a failed run is a failure.
if(FORTGEN_BUILD_TESTING AND FORTGEN_BUILD_METAL_TESTING)
    set(FORTGEN_METAL_COMPILER "")
    set(FORTGEN_METALLIB_COMPILER "")
    find_program(FORTGEN_XCRUN_EXECUTABLE NAMES xcrun)
    if(FORTGEN_XCRUN_EXECUTABLE)
        execute_process(COMMAND ${FORTGEN_XCRUN_EXECUTABLE} --sdk macosx --find metal
            RESULT_VARIABLE fortgen_metal_probe
            OUTPUT_VARIABLE fortgen_metal_path ERROR_QUIET
            OUTPUT_STRIP_TRAILING_WHITESPACE)
        if(fortgen_metal_probe EQUAL 0 AND EXISTS "${fortgen_metal_path}")
            set(FORTGEN_METAL_COMPILER "${fortgen_metal_path}")
        endif()
        execute_process(COMMAND ${FORTGEN_XCRUN_EXECUTABLE} --sdk macosx --find metallib
            RESULT_VARIABLE fortgen_metallib_probe
            OUTPUT_VARIABLE fortgen_metallib_path ERROR_QUIET
            OUTPUT_STRIP_TRAILING_WHITESPACE)
        if(fortgen_metallib_probe EQUAL 0 AND EXISTS "${fortgen_metallib_path}")
            set(FORTGEN_METALLIB_COMPILER "${fortgen_metallib_path}")
        endif()
    endif()
    if(NOT FORTGEN_METAL_COMPILER OR NOT FORTGEN_METALLIB_COMPILER)
        message(STATUS "Metal compiler not found: the Metal device oracle is skipped")
    else()
        # CMake does not probe for an Objective-C++ compiler on its own here.
        if(NOT CMAKE_OBJCXX_COMPILER)
            set(FORTGEN_OBJCXX_COMPILER "")
            if(FORTGEN_XCRUN_EXECUTABLE)
                execute_process(COMMAND ${FORTGEN_XCRUN_EXECUTABLE} --sdk macosx
                    --find clang++ RESULT_VARIABLE fortgen_objcxx_probe
                    OUTPUT_VARIABLE fortgen_objcxx_path ERROR_QUIET
                    OUTPUT_STRIP_TRAILING_WHITESPACE)
                if(fortgen_objcxx_probe EQUAL 0 AND EXISTS "${fortgen_objcxx_path}")
                    set(FORTGEN_OBJCXX_COMPILER "${fortgen_objcxx_path}")
                endif()
            endif()
            if(NOT FORTGEN_OBJCXX_COMPILER)
                find_program(FORTGEN_OBJCXX_COMPILER NAMES clang++)
            endif()
            if(FORTGEN_OBJCXX_COMPILER)
                set(CMAKE_OBJCXX_COMPILER "${FORTGEN_OBJCXX_COMPILER}"
                    CACHE FILEPATH "Objective-C++ compiler for the Metal oracle")
            endif()
        endif()
        if(NOT CMAKE_OBJCXX_COMPILER)
            message(STATUS "No Objective-C++ compiler: the Metal device oracle is skipped")
        else()
            enable_language(OBJCXX)
        endif()
    endif()
    if(CMAKE_OBJCXX_COMPILER AND FORTGEN_METAL_COMPILER AND FORTGEN_METALLIB_COMPILER)
        set(FORTGEN_METAL_SAMPLES 17)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/metal_reciprocal.metal
            COMMAND $<TARGET_FILE:fortgen-codegen> metal
                ${CMAKE_CURRENT_SOURCE_DIR}/test/metal_kernel.fgir
                ${CMAKE_CURRENT_BINARY_DIR}/metal_reciprocal.metal
            DEPENDS fortgen-codegen test/metal_kernel.fgir
            VERBATIM)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.air
            # Nonfinite oracle cases require precise math and ordered operations.
            COMMAND ${FORTGEN_METAL_COMPILER} -fno-fast-math -ffp-contract=off -c
                ${CMAKE_CURRENT_SOURCE_DIR}/test/device/metal_kernel.metal
                -I${CMAKE_CURRENT_BINARY_DIR}
                -DFORTGEN_METAL_SAMPLES=${FORTGEN_METAL_SAMPLES}
                -o ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.air
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/metal_reciprocal.metal
                test/device/metal_kernel.metal
            VERBATIM)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.metallib
            COMMAND ${FORTGEN_METALLIB_COMPILER}
                ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.air
                -o ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.metallib
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.air
            VERBATIM)
        add_executable(test_metal_kernel test/device/test_metal_kernel.mm)
        target_compile_definitions(test_metal_kernel PRIVATE
            FORTGEN_METAL_SAMPLES=${FORTGEN_METAL_SAMPLES}
            FORTGEN_METAL_LIBRARY="${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.metallib")
        target_compile_options(test_metal_kernel PRIVATE -fobjc-arc)
        set_target_properties(test_metal_kernel PROPERTIES
            OBJC_STANDARD 17 OBJC_STANDARD_REQUIRED ON)
        find_library(FORTGEN_METAL_FRAMEWORK NAMES Metal)
        find_library(FORTGEN_FOUNDATION_FRAMEWORK NAMES Foundation)
        target_link_libraries(test_metal_kernel PRIVATE
            ${FORTGEN_METAL_FRAMEWORK} ${FORTGEN_FOUNDATION_FRAMEWORK})
        add_custom_target(fortgen_metal_kernel_library
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/metal_kernel.metallib)
        add_dependencies(test_metal_kernel fortgen_metal_kernel_library)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.air
            COMMAND ${FORTGEN_METAL_COMPILER} -fno-fast-math -ffp-contract=off -c
                ${CMAKE_CURRENT_SOURCE_DIR}/test/device/typed_digit_wrapper.metal
                -I${CMAKE_CURRENT_BINARY_DIR}
                -o ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.air
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metal
                test/device/typed_digit_wrapper.metal VERBATIM)
        add_custom_command(
            OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metallib
            COMMAND ${FORTGEN_METALLIB_COMPILER}
                ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.air
                -o ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metallib
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.air VERBATIM)
        add_custom_target(fortgen_typed_metal_library
            DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metallib)
        add_executable(test_typed_metal test/device/test_typed_metal.mm)
        target_include_directories(test_typed_metal PRIVATE ${CMAKE_CURRENT_BINARY_DIR})
        target_compile_definitions(test_typed_metal PRIVATE
            FORTGEN_TYPED_METAL_LIBRARY="${CMAKE_CURRENT_BINARY_DIR}/typed_digit.metallib")
        target_compile_options(test_typed_metal PRIVATE -fobjc-arc -fno-fast-math
            -ffp-contract=off)
        set_target_properties(test_typed_metal PROPERTIES
            OBJCXX_STANDARD 17 OBJCXX_STANDARD_REQUIRED ON)
        target_link_libraries(test_typed_metal PRIVATE
            ${FORTGEN_METAL_FRAMEWORK} ${FORTGEN_FOUNDATION_FRAMEWORK})
        add_dependencies(test_typed_metal fortgen_typed_metal_library)
        add_test(NAME typed_metal COMMAND test_typed_metal)
        set_tests_properties(typed_metal PROPERTIES SKIP_RETURN_CODE 77)
        add_test(NAME metal_kernel COMMAND test_metal_kernel)
        set_tests_properties(metal_kernel PROPERTIES SKIP_RETURN_CODE 77)
    endif()
endif()

install(TARGETS fortgen fortgen-codegen
    EXPORT fortgenTargets
    ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
    LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
    RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
install(DIRECTORY ${CMAKE_Fortran_MODULE_DIRECTORY}/
    DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}
    FILES_MATCHING PATTERN "*.mod")
install(EXPORT fortgenTargets
    FILE fortgenTargets.cmake
    NAMESPACE fortgen::
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortgen)
include(CMakePackageConfigHelpers)
configure_package_config_file(
    cmake/fortgenConfig.cmake.in
    ${CMAKE_CURRENT_BINARY_DIR}/fortgenConfig.cmake
    INSTALL_DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortgen)
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/fortgenConfig.cmake
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortgen)

if(FORTGEN_BUILD_TESTING)
    add_executable(test_precision_storage test/test_precision_storage.f90)
    target_link_libraries(test_precision_storage PRIVATE fortgen)
    add_test(NAME precision_storage COMMAND test_precision_storage)
    add_executable(generate_precision_fixture test/generate_precision_fixture.f90)
    target_link_libraries(generate_precision_fixture PRIVATE fortgen)
    add_custom_command(OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/precision_family.f90
        COMMAND generate_precision_fixture
            ${CMAKE_CURRENT_SOURCE_DIR}/test/precision_fixture.fgir
            ${CMAKE_CURRENT_BINARY_DIR}/precision_family.f90
        COMMAND ${CMAKE_COMMAND} -E compare_files
            ${CMAKE_CURRENT_BINARY_DIR}/precision_family.f90
            ${CMAKE_CURRENT_SOURCE_DIR}/test/precision_family.f90
        DEPENDS generate_precision_fixture test/precision_fixture.fgir
            test/precision_family.f90 VERBATIM)
    add_executable(test_precision_kernel test/test_precision_kernel.f90
        ${CMAKE_CURRENT_BINARY_DIR}/precision_family.f90)
    target_link_libraries(test_precision_kernel PRIVATE fortgen)
    add_test(NAME precision_kernel COMMAND test_precision_kernel)
endif()

if(FORTGEN_BUILD_TESTING)
    add_executable(test_expr_ir test/test_expr_ir.f90)
    target_link_libraries(test_expr_ir PRIVATE fortgen)
    add_test(NAME test_expr_ir COMMAND test_expr_ir)
endif()
if(FORTGEN_BUILD_TESTING AND Python3_Interpreter_FOUND)
    add_test(NAME test_expr_adapter_differential
        COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/test/test_expr_adapter.py
            $<TARGET_FILE:test_expr_ir>)
    set_tests_properties(test_expr_adapter_differential PROPERTIES
        SKIP_RETURN_CODE 77 ENVIRONMENT "PYTHONPATH=${CMAKE_CURRENT_SOURCE_DIR}/python")
endif()

if(FORTGEN_BUILD_TESTING)
    include(test/tensor/tests.cmake)
    include(test/horner/tests.cmake)
    include(test/lagrange/tests.cmake)
    # These tests compare with quad-precision references. Flang on Apple
    # Silicon has no real128, so they are disabled there, not weakened.
    include(CheckFortranSourceCompiles)
    check_fortran_source_compiles("
program probe
    use, intrinsic :: iso_fortran_env, only: real128
    real(real128) :: x
    x = 1
end program probe" FORTGEN_HAVE_REAL128 SRC_EXT F90)
    if(NOT FORTGEN_HAVE_REAL128)
        message(STATUS "No real128: quad-reference tests are disabled")
        foreach(name compiled_kernel reciprocal_kernel linewrap_kernel
                temporary_names batch_compiled select_compiled horner
                horner_storage lagrange)
            set_target_properties(test_${name} PROPERTIES EXCLUDE_FROM_ALL TRUE)
            set_tests_properties(${name} PROPERTIES DISABLED TRUE)
        endforeach()
    endif()
endif()
