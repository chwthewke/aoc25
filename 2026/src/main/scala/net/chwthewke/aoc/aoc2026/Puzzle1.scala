package net.chwthewke.aoc
package aoc2026

import cats.Id
import cats.syntax.all.*

object Puzzle1 extends Puzzle( 1, Shell.default.reads( Shell.Read.Lines ).returns[Long] ):
  private def byOccurrenceCount( in: Vector[String] ): Vector[Long] =
    in
      .mapFilter( _.toIntOption.map( _.toLong ) )
      .foldMap( n => Map( n -> 1 ) )
      .toVector
      .sortBy( _._2 )
      ._1F

  override def run( in: Vector[String] ): Id[Long] =
    byOccurrenceCount( in ).takeRight( 3 ).product

  override def runBonus( in: Vector[String] ): Id[Long] =
    byOccurrenceCount( in ).take( 3 ).product
