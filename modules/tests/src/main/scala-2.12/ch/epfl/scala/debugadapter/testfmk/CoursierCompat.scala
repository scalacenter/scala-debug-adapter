package ch.epfl.scala.debugadapter.testfmk

import coursier.core.ModuleName
import coursier.core.Organization
import coursier.params.ResolutionParams

// coursier 2.1.24 (last Scala 2.12 release) has no ResolutionParams.copy
private[testfmk] object CoursierCompat {
  def configure(
      params: ResolutionParams,
      keepOptional: Boolean,
      exclusions: Set[(Organization, ModuleName)]
  ): ResolutionParams =
    params
      .withKeepOptionalDependencies(keepOptional)
      .withExclusions(exclusions)
}
