package net.chwthewke.aoc
package aoc2026

import cats.Show
import cats.data.NonEmptyVector
import cats.syntax.all.*

import scala.annotation.tailrec

object Puzzle4
    extends Puzzle( 4, Shell.either.reads( Shell.Read.Lines ).withBonusInput( forSample = true ).returns[Int] ):
  case class Barcode( colors: NonEmptyVector[Option[Char]] ):
    override def toString: String = colors.toVector.map( _.getOrElse( '?' ) ).mkString

  object Barcode:
    given Show[Barcode] = Show.fromToString[Barcode]

  object parsers:
    import cats.parse.*

    val goodColor: Parser[Char]     = Parser.charWhere( c => c >= 'a' && c <= 'z' )
    val badColor: Parser[Unit]      = Parser.char( '?' )
    val color: Parser[Option[Char]] = goodColor.map( _.some ).orElse( badColor.as( none ) )
    val barcode: Parser[Barcode]    = color.rep.map( nel => Barcode( nel.toNev ) )

  def parseBarcode( line: String ): Either[String, Barcode] = parsers.barcode.parseAll( line ).leftMap( _.show )

  def align(
      left: NonEmptyVector[Option[Char]],
      right: NonEmptyVector[Option[Char]]
  ): Option[NonEmptyVector[Option[Char]]] =
    left
      .zipWith( right ):
        case ( None, None )           => none.some
        case ( Some( c ), None )      => c.some.some
        case ( None, Some( c ) )      => c.some.some
        case ( Some( c ), Some( d ) ) => Option.when( c == d )( c.some )
      .sequence

  // slight overengineering to return the winning sequence
  def shorten( barcode: Barcode, length: Int ): Option[Barcode] =
    @tailrec
    def loop( rep: NonEmptyVector[Option[Char]], rem: NonEmptyVector[Option[Char]] ): Option[Barcode] =
      if ( rem.length <= length )
        align( rep, rem ).map( alignedHead => Barcode( alignedHead ++ rep.toVector.drop( alignedHead.length ) ) )
      else
        align( rep, rem ) match
          case None            => None
          case Some( nextRep ) => loop( nextRep, NonEmptyVector.fromVectorUnsafe( rem.toVector.drop( rep.length ) ) )

    val ( h, t ) = barcode.colors.toVector.splitAt( length )
    ( h.toNev, t.toNev ).flatMapN( loop ) // takes care of 0 < length < barcode.colors.length

  def shortest( barcode: Barcode ): Barcode =
    @tailrec
    def loop( n: Int ): Barcode =
      if ( n >= barcode.colors.length ) barcode
      else
        shorten( barcode, n ) match
          case None      => loop( n + 1 )
          case Some( b ) => b
    loop( 1 )

  def allShortest( barcodes: Vector[Barcode] ): Int =
    barcodes
      .map: b =>
        val s = shortest( b )
        // println( show"$b -> $s" )
        s.colors.length
      .sum

  override def run( in: Vector[String] ): Either[String, Int] =
    in
      .traverse( parseBarcode )
      .map( allShortest )

  override def runBonus( in: Vector[String] ): Either[String, Int] =
    parseBarcode( in.mkString ).map: barcode =>
      val instructions = shortest( barcode )
      // println( show"$barcode -> $instructions" )
      instructions.colors.length
