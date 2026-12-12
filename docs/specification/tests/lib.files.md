<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.files

Generated from the kernel test module `hydra.core.test.lib.files` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/files.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.file as file
import hydra.core.lib.effects as effects
import hydra.core.lib.eithers as eithers
import hydra.core.lib.files as files
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.text as text
import hydra.core.model as model
import hydra.core.testing as testing
```

## hydra.core.lib.files primitives

### preservesExistingContentsAndAppends

#### appendFile after writeFile preserves existing contents

**Provisions**: `model.Name{"hydra.core.lib.files.appendFile.preservesExistingContentsAndAppends"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/ap.txt"} "QUI=":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.appendFile
        file.FilePath{"/tmp/hydra-testing/ap.txt"}
        "Q0Q=":binary)
      (λ`_a`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/ap.txt"})))
expected: "ABCD"
```

### copy

#### copiesSingleFile

##### copy duplicates a single file

**Provisions**: `model.Name{"hydra.core.lib.files.copy.copiesSingleFile"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/cp-src.txt"} "Y29waWVk":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.copy
        false
        file.FilePath{"/tmp/hydra-testing/cp-src.txt"}
        file.FilePath{"/tmp/hydra-testing/cp-dst.txt"})
      (λ`_c`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/cp-dst.txt"})))
expected: "copied"
```

#### copiesDirectoryTreeWhenRecursive

##### copy with recursive=true duplicates a directory tree

**Provisions**: `model.Name{"hydra.core.lib.files.copy.copiesDirectoryTreeWhenRecursive"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/cp-dir"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.writeFile
        file.FilePath{"/tmp/hydra-testing/cp-dir/inner.txt"}
        "bmVzdGVk":binary)
      (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
          (files.copy
            true
            file.FilePath{"/tmp/hydra-testing/cp-dir"}
            file.FilePath{"/tmp/hydra-testing/cp-dir-2"})
          (λ`_c`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
              (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
                  (λ`_e`:hydra.core.error.file.FileError. "ERR")
                  (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                      (λ`_e`:string. "<decode error>")
                      (λs:string. s)
                      (text.decodeUtf8 b))
                  r)
              (files.readFile
                file.FilePath{"/tmp/hydra-testing/cp-dir-2/inner.txt"}))))
expected: "nested"
```

##### copy with recursive=true into an already-existing destination directory succeeds

**Provisions**: `model.Name{"hydra.core.lib.files.copy.copiesDirectoryTreeWhenRecursive"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/cp-dir3"})
  (λ`_d1`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.writeFile
        file.FilePath{"/tmp/hydra-testing/cp-dir3/inner.txt"}
        "YWdhaW4=":binary)
      (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
          (files.createDirectory
            false
            file.FilePath{"/tmp/hydra-testing/cp-dir3-dst"})
          (λ`_d2`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
              (files.copy
                true
                file.FilePath{"/tmp/hydra-testing/cp-dir3"}
                file.FilePath{"/tmp/hydra-testing/cp-dir3-dst"})
              (λ`_c`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
                  (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
                      (λ`_e`:hydra.core.error.file.FileError. "ERR")
                      (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                          (λ`_e`:string. "<decode error>")
                          (λs:string. s)
                          (text.decodeUtf8 b))
                      r)
                  (files.readFile
                    file.FilePath{"/tmp/hydra-testing/cp-dir3-dst/inner.txt"})))))
expected: "again"
```

#### errorsOnNonRecursiveDirectory

##### copy with recursive=false on a directory yields an error

**Provisions**: `model.Name{"hydra.core.lib.files.copy.errorsOnNonRecursiveDirectory"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/cp-src-dir"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError unit. eithers.either⟨hydra.core.error.file.FileError⟩⟨unit⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λb:unit. "unexpected success")
          r)
      (files.copy
        false
        file.FilePath{"/tmp/hydra-testing/cp-src-dir"}
        file.FilePath{"/tmp/hydra-testing/cp-src-dir-copy"}))
expected: "ERR"
```

### createsDirectoryThatThenExists

#### createDirectory makes a directory that then exists

**Provisions**: `model.Name{"hydra.core.lib.files.createDirectory.createsDirectoryThatThenExists"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/sub"})
  (λ`_c`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λb:boolean. literals.printBoolean b)
          r)
      (files.exists file.FilePath{"/tmp/hydra-testing/sub"}))
expected: "true"
```

### exists

#### falseForMissingPath

##### exists is false for a missing path

**Provisions**: `model.Name{"hydra.core.lib.files.exists.falseForMissingPath"}`

```
actual: effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
  (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
      (λ`_e`:hydra.core.error.file.FileError. "ERR")
      (λb:boolean. literals.printBoolean b)
      r)
  (files.exists file.FilePath{"/tmp/hydra-testing/nope.txt"})
expected: "false"
```

#### trueAfterCreation

##### exists is true after writeFile

**Provisions**: `model.Name{"hydra.core.lib.files.exists.trueAfterCreation"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/there.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λb:boolean. literals.printBoolean b)
          r)
      (files.exists file.FilePath{"/tmp/hydra-testing/there.txt"}))
expected: "true"
```

### listsImmediateEntries

#### listDirectory reports the number of entries

**Provisions**: `model.Name{"hydra.core.lib.files.listDirectory.listsImmediateEntries"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/only.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError (list file.FilePath)⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError (list file.FilePath). eithers.either⟨hydra.core.error.file.FileError⟩⟨list file.FilePath⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λentries:list file.FilePath. literals.printInt32
              (lists.length⟨file.FilePath⟩ entries))
          r)
      (files.listDirectory file.FilePath{"/tmp/hydra-testing"}))
expected: "1"
```

### roundTripsWithWriteFile

#### writeFile then readFile round-trips the contents

**Provisions**: `model.Name{"hydra.core.lib.files.readFile.roundTripsWithWriteFile"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/rw.txt"} "aGVsbG8gd29ybGQ=":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
              (λ`_e`:string. "<decode error>")
              (λs:string. s)
              (text.decodeUtf8 b))
          r)
      (files.readFile file.FilePath{"/tmp/hydra-testing/rw.txt"}))
expected: "hello world"
```

### removeDirectory

#### removesEmptyDirectoryWhenNonRecursive

##### removeDirectory with recursive=false removes an empty directory

**Provisions**: `model.Name{"hydra.core.lib.files.removeDirectory.removesEmptyDirectoryWhenNonRecursive"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/rmdir-empty"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.removeDirectory
        false
        file.FilePath{"/tmp/hydra-testing/rmdir-empty"})
      (λ`_r`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:boolean. literals.printBoolean b)
              r)
          (files.exists
            file.FilePath{"/tmp/hydra-testing/rmdir-empty"})))
expected: "false"
```

#### errorsOnNonEmptyDirectoryWhenNonRecursive

##### removeDirectory with recursive=false on a non-empty directory yields an error

**Provisions**: `model.Name{"hydra.core.lib.files.removeDirectory.errorsOnNonEmptyDirectoryWhenNonRecursive"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/rmdir-nonempty"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.writeFile
        file.FilePath{"/tmp/hydra-testing/rmdir-nonempty/inner.txt"}
        "eA==":binary)
      (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError unit. eithers.either⟨hydra.core.error.file.FileError⟩⟨unit⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:unit. "unexpected success")
              r)
          (files.removeDirectory
            false
            file.FilePath{"/tmp/hydra-testing/rmdir-nonempty"})))
expected: "ERR"
```

#### removesPopulatedDirectoryWhenRecursive

##### removeDirectory with recursive=true removes a populated directory

**Provisions**: `model.Name{"hydra.core.lib.files.removeDirectory.removesPopulatedDirectoryWhenRecursive"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/rmdir-full"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.writeFile
        file.FilePath{"/tmp/hydra-testing/rmdir-full/inner.txt"}
        "eA==":binary)
      (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
          (files.removeDirectory
            true
            file.FilePath{"/tmp/hydra-testing/rmdir-full"})
          (λ`_r`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
              (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
                  (λ`_e`:hydra.core.error.file.FileError. "ERR")
                  (λb:boolean. literals.printBoolean b)
                  r)
              (files.exists
                file.FilePath{"/tmp/hydra-testing/rmdir-full"}))))
expected: "false"
```

### deletesFileSoItNoLongerExists

#### removeFile deletes a file so it no longer exists

**Provisions**: `model.Name{"hydra.core.lib.files.removeFile.deletesFileSoItNoLongerExists"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/rm.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.removeFile file.FilePath{"/tmp/hydra-testing/rm.txt"})
      (λ`_r`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:boolean. literals.printBoolean b)
              r)
          (files.exists
            file.FilePath{"/tmp/hydra-testing/rm.txt"})))
expected: "false"
```

### movesToNewPathPreservingContents

#### rename moves a file to a new path

**Provisions**: `model.Name{"hydra.core.lib.files.rename.movesToNewPathPreservingContents"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/old.txt"} "bW92ZWQ=":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.rename
        file.FilePath{"/tmp/hydra-testing/old.txt"}
        file.FilePath{"/tmp/hydra-testing/new.txt"})
      (λ`_r`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/new.txt"})))
expected: "moved"
```

### status

#### reportsCorrectTypeAndSizeForRegularFileAndDirectory

##### status reports the type and size of a regular file

**Provisions**: `model.Name{"hydra.core.lib.files.status.reportsCorrectTypeAndSizeForRegularFileAndDirectory"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/stat.txt"} "MTIzNDU=":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λs:file.FileStatus. literals.printInt64
              (file.FileStatus/size s))
          r)
      (files.status true file.FilePath{"/tmp/hydra-testing/stat.txt"}))
expected: "5"
```

##### status reports directory as the file type

**Provisions**: `model.Name{"hydra.core.lib.files.status.reportsCorrectTypeAndSizeForRegularFileAndDirectory"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createDirectory false file.FilePath{"/tmp/hydra-testing/stat-dir"})
  (λ`_d`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λs:file.FileStatus. case file.FileType (file.FileStatus/fileType s) {
              block = λ`_x`:unit. "block",
              character = λ`_x`:unit. "character",
              directory = λ`_x`:unit. "directory",
              fifo = λ`_x`:unit. "fifo",
              regular = λ`_x`:unit. "regular",
              link = λ`_x`:unit. "link",
              socket = λ`_x`:unit. "socket"})
          r)
      (files.status true file.FilePath{"/tmp/hydra-testing/stat-dir"}))
expected: "directory"
```

#### notFoundOnMissingOrDanglingTarget

##### status on a missing path yields an error

**Provisions**: `model.Name{"hydra.core.lib.files.status.notFoundOnMissingOrDanglingTarget"}`

```
actual: effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
  (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
      (λ`_e`:hydra.core.error.file.FileError. "ERR")
      (λs:file.FileStatus. "unexpected success")
      r)
  (files.status true file.FilePath{"/tmp/hydra-testing/stat-missing.txt"})
expected: "ERR"
```

### symlinks

#### createsLinkObservableAsLinkType

##### createSymlink then status(false) reports fileType link

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.createsLinkObservableAsLinkType"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/link-target.txt"} "dGFyZ2V0IGNvbnRlbnRz":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/link-target.txt"}
        file.FilePath{"/tmp/hydra-testing/link-to-target"})
      (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λs:file.FileStatus. case file.FileType (file.FileStatus/fileType s) {
                  block = λ`_x`:unit. "block",
                  character = λ`_x`:unit. "character",
                  directory = λ`_x`:unit. "directory",
                  fifo = λ`_x`:unit. "fifo",
                  regular = λ`_x`:unit. "regular",
                  link = λ`_x`:unit. "link",
                  socket = λ`_x`:unit. "socket"})
              r)
          (files.status
            false
            file.FilePath{"/tmp/hydra-testing/link-to-target"})))
expected: "link"
```

#### followLinksControlsLinkResolution

##### status(false) on a symlink reports fileType link, not the target's type

**Provisions**: `model.Name{"hydra.core.lib.files.status.followLinksControlsLinkResolution"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/link-target4.txt"} "NDMyMQ==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/link-target4.txt"}
        file.FilePath{"/tmp/hydra-testing/link-to-target4"})
      (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λs:file.FileStatus. case file.FileType (file.FileStatus/fileType s) {
                  block = λ`_x`:unit. "block",
                  character = λ`_x`:unit. "character",
                  directory = λ`_x`:unit. "directory",
                  fifo = λ`_x`:unit. "fifo",
                  regular = λ`_x`:unit. "regular",
                  link = λ`_x`:unit. "link",
                  socket = λ`_x`:unit. "socket"})
              r)
          (files.status
            false
            file.FilePath{"/tmp/hydra-testing/link-to-target4"})))
expected: "link"
```

##### status(true) on a symlink reports the target's status

**Provisions**: `model.Name{"hydra.core.lib.files.status.followLinksControlsLinkResolution"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/link-target3.txt"} "MTIzNA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/link-target3.txt"}
        file.FilePath{"/tmp/hydra-testing/link-to-target3"})
      (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λs:file.FileStatus. case file.FileType (file.FileStatus/fileType s) {
                  block = λ`_x`:unit. "block",
                  character = λ`_x`:unit. "character",
                  directory = λ`_x`:unit. "directory",
                  fifo = λ`_x`:unit. "fifo",
                  regular = λ`_x`:unit. "regular",
                  link = λ`_x`:unit. "link",
                  socket = λ`_x`:unit. "socket"})
              r)
          (files.status
            true
            file.FilePath{"/tmp/hydra-testing/link-to-target3"})))
expected: "regular"
```

#### allowsDanglingTargets

##### createSymlink to a nonexistent target then status(false) reports link, not an error

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.allowsDanglingTargets"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createSymlink
    file.FilePath{"/tmp/hydra-testing/does-not-exist.txt"}
    file.FilePath{"/tmp/hydra-testing/dangling-link"})
  (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λs:file.FileStatus. case file.FileType (file.FileStatus/fileType s) {
              block = λ`_x`:unit. "block",
              character = λ`_x`:unit. "character",
              directory = λ`_x`:unit. "directory",
              fifo = λ`_x`:unit. "fifo",
              regular = λ`_x`:unit. "regular",
              link = λ`_x`:unit. "link",
              socket = λ`_x`:unit. "socket"})
          r)
      (files.status false file.FilePath{"/tmp/hydra-testing/dangling-link"}))
expected: "link"
```

##### a dangling symlink is not found when followed with status(true)

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.allowsDanglingTargets"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createSymlink
    file.FilePath{"/tmp/hydra-testing/still-does-not-exist.txt"}
    file.FilePath{"/tmp/hydra-testing/dangling-link2"})
  (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FileStatus⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FileStatus. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FileStatus⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λs:file.FileStatus. "unexpected success")
          r)
      (files.status true file.FilePath{"/tmp/hydra-testing/dangling-link2"}))
expected: "ERR"
```

##### a dangling symlink is reported absent by exists

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.allowsDanglingTargets"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createSymlink
    file.FilePath{"/tmp/hydra-testing/yet-another-missing.txt"}
    file.FilePath{"/tmp/hydra-testing/dangling-link3"})
  (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError boolean⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError boolean. eithers.either⟨hydra.core.error.file.FileError⟩⟨boolean⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λb:boolean. literals.printBoolean b)
          r)
      (files.exists file.FilePath{"/tmp/hydra-testing/dangling-link3"}))
expected: "false"
```

#### preservesTargetVerbatim

##### createSymlink preserves a relative target verbatim

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.preservesTargetVerbatim"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createSymlink file.FilePath{"relative-target.txt"} file.FilePath{"/tmp/hydra-testing/relative-link"})
  (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FilePath⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FilePath. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FilePath⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λt:file.FilePath. file.FilePath/ t)
          r)
      (files.readSymlink file.FilePath{"/tmp/hydra-testing/relative-link"}))
expected: "relative-target.txt"
```

#### returnsStoredTargetVerbatim

##### readSymlink returns the target verbatim

**Provisions**: `model.Name{"hydra.core.lib.files.readSymlink.returnsStoredTargetVerbatim"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/link-target2.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/link-target2.txt"}
        file.FilePath{"/tmp/hydra-testing/link-to-target2"})
      (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FilePath⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError file.FilePath. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FilePath⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λt:file.FilePath. file.FilePath/ t)
              r)
          (files.readSymlink
            file.FilePath{"/tmp/hydra-testing/link-to-target2"})))
expected: "/tmp/hydra-testing/link-target2.txt"
```

#### errorsOnExistingLinkPath

##### createSymlink over an existing file yields alreadyExists

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.errorsOnExistingLinkPath"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/occupied.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError unit. eithers.either⟨hydra.core.error.file.FileError⟩⟨unit⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λ`_u`:unit. "unexpected success")
          r)
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/some-target"}
        file.FilePath{"/tmp/hydra-testing/occupied.txt"}))
expected: "ERR"
```

##### createSymlink over an existing dangling symlink yields alreadyExists

**Provisions**: `model.Name{"hydra.core.lib.files.createSymlink.errorsOnExistingLinkPath"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.createSymlink file.FilePath{"/tmp/hydra-testing/missing-target"} file.FilePath{"/tmp/hydra-testing/occupied-link"})
  (λ`_l`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError unit. eithers.either⟨hydra.core.error.file.FileError⟩⟨unit⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λ`_u`:unit. "unexpected success")
          r)
      (files.createSymlink
        file.FilePath{"/tmp/hydra-testing/another-target"}
        file.FilePath{"/tmp/hydra-testing/occupied-link"}))
expected: "ERR"
```

#### errorsOnNonLinkOrMissingPath

##### readSymlink on a regular file yields invalidPath

**Provisions**: `model.Name{"hydra.core.lib.files.readSymlink.errorsOnNonLinkOrMissingPath"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/not-a-link.txt"} "eA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError file.FilePath⟩⟨string⟩
      (λr:either hydra.core.error.file.FileError file.FilePath. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FilePath⟩⟨string⟩
          (λ`_e`:hydra.core.error.file.FileError. "ERR")
          (λt:file.FilePath. "unexpected success")
          r)
      (files.readSymlink file.FilePath{"/tmp/hydra-testing/not-a-link.txt"}))
expected: "ERR"
```

##### readSymlink on a missing path yields notFound

**Provisions**: `model.Name{"hydra.core.lib.files.readSymlink.errorsOnNonLinkOrMissingPath"}`

```
actual: effects.map⟨either hydra.core.error.file.FileError file.FilePath⟩⟨string⟩
  (λr:either hydra.core.error.file.FileError file.FilePath. eithers.either⟨hydra.core.error.file.FileError⟩⟨file.FilePath⟩⟨string⟩
      (λ`_e`:hydra.core.error.file.FileError. "ERR")
      (λt:file.FilePath. "unexpected success")
      r)
  (files.readSymlink file.FilePath{"/tmp/hydra-testing/no-such-link"})
expected: "ERR"
```

### replacesCompleteFileContents

#### writeFile replaces existing contents entirely, not appends

**Provisions**: `model.Name{"hydra.core.lib.files.writeFile.replacesCompleteFileContents"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/overwrite.txt"} "YSBtdWNoIGxvbmdlciBvcmlnaW5hbCBzdHJpbmc=":binary)
  (λ`_w1`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.writeFile
        file.FilePath{"/tmp/hydra-testing/overwrite.txt"}
        "c2hvcnQ=":binary)
      (λ`_w2`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/overwrite.txt"})))
expected: "short"
```
