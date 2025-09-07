{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Shader (compile) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Control
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Cont (ContT (ContT), evalContT)
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.String qualified as String
import Foreign qualified
import Foreign.C qualified as C
import Language.C.Inline qualified as C
import Language.C.Inline.Context qualified as C.Context
import Language.C.Types qualified as C.Types
import SDL qualified

newtype Compiler = Compiler (Foreign.Ptr ())

newtype CompilerOptions = CompilerOptions (Foreign.Ptr ())

newtype CompilationResult = CompilationResult (Foreign.Ptr ())

C.context $
  C.baseCtx
    <> C.bsCtx
    <> mempty
      { C.Context.ctxTypesTable =
          [ (C.Types.TypeName "shaderc_compiler_t", [t|Compiler|])
          , (C.Types.TypeName "shaderc_compile_options_t", [t|CompilerOptions|])
          , (C.Types.TypeName "shaderc_compilation_result_t", [t|CompilationResult|])
          ]
      }

C.include "<shaderc/shaderc.h>"
C.include "<shaderc/status.h>"
C.include "<shaderc/env.h>"

compile :: SDL.GPUShaderStage -> FilePath -> BS.ByteString -> IO BS.ByteString
compile stage file_path src = evalContT do
  compiler :: Compiler <- createCompiler
  Control.when (coerce compiler == Foreign.nullPtr) $ error "Something went wrong when initializing SPIR-V compiler"

  options :: CompilerOptions <- createCompilerOptions
  Control.when (coerce options == Foreign.nullPtr) $ error "Something went wrong when initializing SPIR-V compiler options"

  Trans.lift
    [C.block|
      void {
        shaderc_compile_options_set_warnings_as_errors($(shaderc_compile_options_t options));
        shaderc_compile_options_set_source_language($(shaderc_compile_options_t options), shaderc_source_language_glsl);
        shaderc_compile_options_set_target_env($(shaderc_compile_options_t options), shaderc_target_env_vulkan, shaderc_env_version_vulkan_1_3);
        shaderc_compile_options_set_target_spirv($(shaderc_compile_options_t options), shaderc_spirv_version_1_6);
      }
    |]

  let fp :: BS.ByteString = String.fromString file_path
      shaderKind :: C.CInt =
        case stage of
          SDL.GPUShaderStageVertex -> [C.pure| int { shaderc_glsl_vertex_shader } |]
          SDL.GPUShaderStageFragment -> [C.pure| int { shaderc_glsl_fragment_shader } |]

  result <- ContT $
    Exception.bracket
      [C.exp| shaderc_compilation_result_t {
                shaderc_compile_into_spv($(shaderc_compiler_t compiler),
                                        $bs-ptr:src,
                                        $bs-len:src,
                                        $(int shaderKind),
                                        $bs-cstr:fp,
                                        "main",
                                        $(shaderc_compile_options_t options))
              } |]
      \result -> [C.exp| void { shaderc_result_release($(shaderc_compilation_result_t result)) } |]
  Control.when (coerce result == Foreign.nullPtr) $ error "Something went wrong when running SPIR-V compiler"

  Trans.lift do
    (Foreign.toBool -> success) <- [C.exp| bool { shaderc_result_get_compilation_status($(shaderc_compilation_result_t result)) == shaderc_compilation_status_success } |]
    Control.unless success do
      msg :: String <- C.peekCString =<< [C.exp| const char* { shaderc_result_get_error_message($(shaderc_compilation_result_t result)) } |]
      error $ "\x1b[31mShader compilation error at " <> msg <> "\x1b[0m"

    (fromEnum -> spvSize) <- [C.exp| size_t { shaderc_result_get_length($(shaderc_compilation_result_t result)) } |]
    spv :: C.CString <- [C.exp| const char* { shaderc_result_get_bytes($(shaderc_compilation_result_t result)) } |]
    BS.packCStringLen (spv, spvSize)
 where
  createCompiler :: ContT r IO Compiler
  createCompiler = ContT $ Exception.bracket
    [C.exp| shaderc_compiler_t { shaderc_compiler_initialize() } |]
    \compiler -> [C.exp| void { shaderc_compiler_release($(shaderc_compiler_t compiler)) } |]

  createCompilerOptions :: ContT r IO CompilerOptions
  createCompilerOptions = ContT $ Exception.bracket
    [C.exp| shaderc_compile_options_t { shaderc_compile_options_initialize() } |]
    \options -> [C.exp| void { shaderc_compile_options_release($(shaderc_compile_options_t options)) } |]
