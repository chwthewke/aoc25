package net.chwthewke.aoc
package aoc2026

import cats.syntax.all.*
import scala.annotation.tailrec
import scala.collection.immutable.SortedMap

object Puzzle2 extends Puzzle( 2, Shell.default.reads( Shell.Read.Lines ).returns[String] ):
  val stopsPat: String = "roygbv"

  def dist( from: Char, to: Char ): Int =
    val x = stopsPat.indexOf( from )
    val y = ( stopsPat + stopsPat ).indexOf( to, x + 1 )
    y - x

  def distOf( program: String ): Int =
    program
      .foldLeft( ( 'r', 0 ) ):
        case ( ( pos, distAcc ), next ) =>
          ( next, distAcc + dist( pos, next ) )
      ._2

  override def run( in: Vector[String] ): String =
    in.map( distOf ).mkString( "\n" )

  val distsFrom: Map[Char, SortedMap[Int, Char]] =
    given intOrd: Ordering[Int] = Ordering.Int.reverse
    stopsPat.map( from => from -> stopsPat.map( to => dist( from, to ) -> to ).to( SortedMap ) ).toMap

  def maxDist( program: String ): Int =
    @tailrec
    def loop( instrs: Map[Char, Int], pos: Char, acc: Int ): Int =
      val available = instrs.keySet
      distsFrom( pos ).find { case ( _, c ) => available( c ) } match
        case Some( ( n, c ) ) => loop( instrs.updatedWith( c )( _.map( _ - 1 ).filter( _ > 0 ) ), c, acc + n )
        case None             => acc
    loop( program.toVector.foldMap( c => Map( c -> 1 ) ), 'r', 0 )

  override def runBonus( in: Vector[String] ): String =
    in.map( maxDist ).mkString( "\n" )
