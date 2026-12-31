(copy_files
 (files ../host/documents/test/*.semla))

(subdir
 programs
 (copy_files
  (files ../../host/documents/test/programs/*.semla)))

(subdir
 document
 (copy_files
  (files ../../host/documents/test/document/*.semla)))

(subdir
 wasm
 (copy_files
  (files ../../host/documents/test/wasm/*.semla)))
