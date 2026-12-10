package ch.epfl.scala.debugadapter.testfmk

import coursier.core.ModuleName
import coursier.core.Organization
import coursier.params.ResolutionParams

private[testfmk] object CoursierCompat {
  // coursier 2.1.25+ deprecates (2.13) or drops (3) the ResolutionParams.with* setters in favor of copy
  def configure(
      params: ResolutionParams,
      keepOptional: Boolean,
      exclusions: Set[(Organization, ModuleName)]
  ): ResolutionParams =
    params.copy(keepOptionalDependencies = keepOptional, exclusions = exclusions)
}
