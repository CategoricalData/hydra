<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.system

Generated from the kernel test module `hydra.core.test.lib.system` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/system.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.error.system as error.system
import hydra.core.file as file
import hydra.core.lib.effects as effects
import hydra.core.lib.eithers as eithers
import hydra.core.lib.equality as equality
import hydra.core.lib.literals as literals
import hydra.core.lib.logic as logic
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.ordering as ordering
import hydra.core.lib.strings as strings
import hydra.core.lib.system as lib.system
import hydra.core.lib.text as text
import hydra.core.model as model
import hydra.core.system as system
import hydra.core.testing as testing
import hydra.core.time as time
```

## hydra.core.lib.system primitives

### execute

#### capturesStdoutByteExactly

##### captures stdout

**Provisions**: `model.Name{"hydra.core.lib.system.execute.capturesStdoutByteExactly"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/bin/echo"},
      arguments = ["hydra"],
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "hydra\n"
```

##### passes multiple arguments through to stdout

**Provisions**: `model.Name{"hydra.core.lib.system.execute.capturesStdoutByteExactly"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/bin/echo"},
      arguments = ["a", "b", "c"],
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "a b c\n"
```

##### captures stdout byte-exactly (no newline translation)

**Provisions**: `model.Name{"hydra.core.lib.system.execute.capturesStdoutByteExactly"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/usr/bin/printf"},
      arguments = ["abc"],
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "abc"
```

#### reportsExitStatusAsRight

##### reports exit status zero for a successful program

**Provisions**: `model.Name{"hydra.core.lib.system.execute.reportsExitStatusAsRight"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. literals.printInt32
          (system.StatusCode/
            (system.ProcessResult/exitCode r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/usr/bin/true"},
      arguments = []⟨string⟩,
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "0"
```

##### reports a non-zero exit status as right (not an error)

**Provisions**: `model.Name{"hydra.core.lib.system.execute.reportsExitStatusAsRight"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. literals.printBoolean
          (ordering.gt⟨int32⟩
            (system.StatusCode/
              (system.ProcessResult/exitCode r))
            0:int32))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/usr/bin/false"},
      arguments = []⟨string⟩,
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "true"
```

#### capturesStderrSeparately

##### captures stderr separately from stdout

**Provisions**: `model.Name{"hydra.core.lib.system.execute.capturesStderrSeparately"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. literals.printBoolean
          (logic.not
            (strings.isEmpty
              (eithers.either⟨string⟩⟨string⟩⟨string⟩
                (λ`_e`:string. "<decode error>")
                (λs:string. s)
                (text.decodeUtf8
                  (system.ProcessResult/stderr r))))))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/bin/ls"},
      arguments = ["/hydra-nonexistent-498"],
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "true"
```

##### leaves stdout empty when a program writes only to stderr

**Provisions**: `model.Name{"hydra.core.lib.system.execute.capturesStderrSeparately"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/bin/ls"},
      arguments = ["/hydra-nonexistent-498"],
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: ""
```

#### honorsWorkingDirectoryAndEnvironmentFields

##### honors the workingDirectory field

**Provisions**: `model.Name{"hydra.core.lib.system.execute.honorsWorkingDirectoryAndEnvironmentFields"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/bin/pwd"},
      arguments = []⟨string⟩,
      workingDirectory = given file.FilePath{"/"},
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "/\n"
```

##### honors the environment field (replacing the child environment)

**Provisions**: `model.Name{"hydra.core.lib.system.execute.honorsWorkingDirectoryAndEnvironmentFields"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λr:system.ProcessResult. eithers.either⟨string⟩⟨string⟩⟨string⟩
          (λ`_e`:string. "<decode error>")
          (λs:string. s)
          (text.decodeUtf8
            (system.ProcessResult/stdout r)))
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/usr/bin/env"},
      arguments = []⟨string⟩,
      workingDirectory = none⟨file.FilePath⟩,
      environment = given map{system.EnvironmentVariable{"HYDRA_X"} = "hydra-value"}})
expected: "HYDRA_X=hydra-value\n"
```

#### leftCommandNotFoundOnMissingProgram

##### yields left(commandNotFound) for a missing program

**Provisions**: `model.Name{"hydra.core.lib.system.execute.leftCommandNotFoundOnMissingProgram"}`

```
actual: effects.map⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
  (λr:either error.system.SystemError system.ProcessResult. eithers.either⟨error.system.SystemError⟩⟨system.ProcessResult⟩⟨string⟩
      (λe:error.system.SystemError. case error.system.SystemError e {
          commandNotFound = λ`_p`:file.FilePath. "commandNotFound",
          permissionDenied = λ`_p`:file.FilePath. "permissionDenied",
          invalidWorkingDirectory = λ`_p`:file.FilePath. "invalidWorkingDirectory",
          interrupted = λ`_u`:unit. "interrupted",
          other = λ`_m`:string. "other"})
      (λ`_r`:system.ProcessResult. "<ran>")
      r)
  (lib.system.execute
    system.Command{
      program = file.FilePath{"/hydra/no/such/program-498"},
      arguments = []⟨string⟩,
      workingDirectory = none⟨file.FilePath⟩,
      environment = none⟨map system.EnvironmentVariable string⟩})
expected: "commandNotFound"
```

### returnsExactEnvironmentContents

#### does not contain a guaranteed-absent variable

**Provisions**: `model.Name{"hydra.core.lib.system.getEnvironment.returnsExactEnvironmentContents"}`

```
actual: effects.map⟨map system.EnvironmentVariable string⟩⟨string⟩
  (λm:map system.EnvironmentVariable string. literals.printBoolean
      (maps.member⟨system.EnvironmentVariable⟩⟨string⟩
        system.EnvironmentVariable{"HYDRA_DEFINITELY_NOT_SET_498"}
        m))
  lib.system.getEnvironment
expected: "false"
```

### noneForAbsentVariable

#### yields none for a guaranteed-absent variable

**Provisions**: `model.Name{"hydra.core.lib.system.getEnvironmentVariable.noneForAbsentVariable"}`

```
actual: effects.map⟨optional string⟩⟨string⟩
  (λm:optional string. optionals.withDefault⟨string⟩ "absent" m)
  (lib.system.getEnvironmentVariable system.EnvironmentVariable{"HYDRA_DEFINITELY_NOT_SET_498"})
expected: "absent"
```

### getTime

#### returnsPositiveEpochSeconds

##### returns a positive number of seconds since the epoch

**Provisions**: `model.Name{"hydra.core.lib.system.getTime.returnsPositiveEpochSeconds"}`

```
actual: effects.map⟨time.Timespec⟩⟨string⟩
  (λt:time.Timespec. literals.printBoolean (ordering.gt⟨int64⟩ (time.Timespec/seconds t) 0:int64))
  lib.system.getTime
expected: "true"
```

#### returnsNanosecondsInValidRange

##### returns nanoseconds within the range [0, 1000000000)

**Provisions**: `model.Name{"hydra.core.lib.system.getTime.returnsNanosecondsInValidRange"}`

```
actual: effects.map⟨time.Timespec⟩⟨string⟩
  (λt:time.Timespec. literals.printBoolean
      (logic.and
        (ordering.gte⟨uint32⟩ (time.Timespec/nanoseconds t) 0:uint32)
        (ordering.lt⟨uint32⟩ (time.Timespec/nanoseconds t) 1000000000:uint32)))
  lib.system.getTime
expected: "true"
```

#### readsTheClockWhenRun

##### a read after a pause is later than a read before it

**Provisions**: `model.Name{"hydra.core.lib.system.getTime.readsTheClockWhenRun"}`

```
actual: effects.bind⟨time.Timespec⟩⟨string⟩
  lib.system.getTime
  (λt1:time.Timespec. effects.bind⟨either error.system.SystemError system.ProcessResult⟩⟨string⟩
      (lib.system.execute
        system.Command{
          program = file.FilePath{"/bin/sleep"},
          arguments = ["0.05"],
          workingDirectory = none⟨file.FilePath⟩,
          environment = none⟨map system.EnvironmentVariable string⟩})
      (λ`_r`:either error.system.SystemError system.ProcessResult. effects.map⟨time.Timespec⟩⟨string⟩
          (λt2:time.Timespec. literals.printBoolean
              (logic.or
                (ordering.gt⟨int64⟩
                  (time.Timespec/seconds t2)
                  (time.Timespec/seconds t1))
                (logic.and
                  (equality.equal⟨int64⟩
                    (time.Timespec/seconds t2)
                    (time.Timespec/seconds t1))
                  (ordering.gt⟨uint32⟩
                    (time.Timespec/nanoseconds t2)
                    (time.Timespec/nanoseconds t1)))))
          lib.system.getTime))
expected: "true"
```

### returnsNonEmptyPath

#### returns a non-empty path

**Provisions**: `model.Name{"hydra.core.lib.system.getWorkingDirectory.returnsNonEmptyPath"}`

```
actual: effects.map⟨either error.system.SystemError file.FilePath⟩⟨string⟩
  (λr:either error.system.SystemError file.FilePath. eithers.either⟨error.system.SystemError⟩⟨file.FilePath⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λp:file.FilePath. literals.printBoolean
          (logic.not (strings.isEmpty (file.FilePath/ p))))
      r)
  lib.system.getWorkingDirectory
expected: "true"
```

### writeStderr

#### succeeds when writing an empty byte string

```
actual: effects.map⟨either error.system.SystemError unit⟩⟨string⟩
  (λr:either error.system.SystemError unit. eithers.either⟨error.system.SystemError⟩⟨unit⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λ`_u`:unit. "OK")
      r)
  (lib.system.writeStderr (text.encodeUtf8 ""))
expected: "OK"
```

### writeStdout

#### succeeds when writing an empty byte string

```
actual: effects.map⟨either error.system.SystemError unit⟩⟨string⟩
  (λr:either error.system.SystemError unit. eithers.either⟨error.system.SystemError⟩⟨unit⟩⟨string⟩
      (λ`_e`:error.system.SystemError. "ERR")
      (λ`_u`:unit. "OK")
      r)
  (lib.system.writeStdout (text.encodeUtf8 ""))
expected: "OK"
```
