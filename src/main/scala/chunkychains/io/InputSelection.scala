// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import scala.util.control.NonFatal

/** Plans input/output paths without creating directories or overwriting files. */
object InputSelection:
  case class Item(input: os.Path, output: os.Path)
  case class Plan(items: Vector[Item], isDirectory: Boolean)

  /** `output` names a file for one input, or a directory for a directory input. */
  def plan(input: os.Path, output: Option[os.Path] = None): Either[String, Plan] =
    try
      if os.isDir(input) then
        val outputDir = output.getOrElse(input)
        if os.exists(outputDir) && !os.isDir(outputDir) then
          Left(s"Output directory is not a directory: $outputDir")
        else
          val files = os.list(input).filter(p => os.isFile(p) && p.ext == "gv").sortBy(_.last)
          if files.isEmpty then Left(s"No .gv files found in: $input")
          else
            Right(Plan(files.map(p => Item(p, outputDir / s"${p.baseName}.html")).toVector, true))
      else if !os.isFile(input) then Left(s"Input is not a file or directory: $input")
      else if input.ext != "gv" then Left(s"Input is not a .gv file: $input")
      else
        val dest = output.getOrElse(os.pwd / s"${input.baseName}.html")
        if os.isDir(dest) then Left(s"Output is a directory, not an HTML file: $dest")
        else if input == dest then Left(s"Input and output must be different files: $input")
        else Right(Plan(Vector(Item(input, dest)), false))
    catch case NonFatal(e) => Left(s"Cannot inspect input or output path: ${e.getMessage}")
  end plan
end InputSelection
