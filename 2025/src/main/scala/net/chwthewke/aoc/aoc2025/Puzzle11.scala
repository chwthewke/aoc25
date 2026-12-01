package net.chwthewke.aoc
package aoc2025

import cats.parse.Parser
import cats.parse.Rfc5234
import cats.syntax.all.*
import scala.annotation.tailrec

object Puzzle11 extends Puzzle( 11, Shell.either.returns[Long] ):
  object parsers:
    val label: Parser[String]                 = Rfc5234.alpha.rep.string
    val line: Parser[( String, Set[String] )] =
      (
        label <* Parser.char( ':' ) <* Rfc5234.wsp.rep0,
        label.repSep( Rfc5234.wsp.rep )
      ).mapN: ( f, t ) =>
        ( f, t.toList.toSet )

  case class Connections( contents: Vector[( String, Set[String] )] ):

    def countPaths( adj: SMat, i: Int, j: Int ): Long =
      @tailrec
      def go( e: Int, m: SMat, acc: Long ): Long =
        println( e )
        if ( e >= adj.size ) acc
        else go( e + 1, m.mul( adj ), acc + m.get( i, j ) )
      go( 1, adj, 0L )

    def numPaths( s: String, e: String ): Option[Long] =
      val k: Vector[String] =
        contents
          .foldMap:
            case ( f, t ) => t + f
          .toVector
      val by = contents.toMap
      for {
        is  <- Some( k.indexOf( s ) ).filter( _ >= 0 )
        ie  <- Some( k.indexOf( e ) ).filter( _ >= 0 )
        adj <-
          SMat(
            k.indices.toVector.map: i =>
              k.indices.toVector.map: j =>
                if ( by.get( k( i ) ).exists( _.contains( k( j ) ) ) ) 1L else 0L
          )
      } yield countPaths( adj, is, ie )

  class SMat( val values: Vector[Vector[Long]] ): // by row
    def get( i: Int, j: Int ): Long = values( i )( j )
    def size: Int                   = values.length
    def transpose: SMat             = new SMat( values.transpose )

    def mul( m: SMat ): SMat =
      val mt = m.transpose
      val n  = values.indices.toVector
      new SMat( n.map( i => n.map( j => values( i ).zip( mt.values( j ) ).foldMap { case ( a, b ) => a * b } ) ) )

//    def exp( n: Int ): SMat =
//      if ( n == 0 ) SMat.id( size )
//      else if ( n == 1 ) this
//      else if ( n % 2 == 0 ) mul( this ).exp( n / 2 )
//      else mul( exp( n - 1 ) )

  object SMat:
    def id( n: Int ): SMat =
      new SMat(
        1.to( n ).toVector.map( i => Vector.fill( n )( 0L ).updated( i - 1, 1L ) )
      )

    def apply( values: Vector[Vector[Long]] ): Option[SMat] =
      Option.when( values.forall( _.length == values.length ) )( new SMat( values ) )

  override def run( in: Vector[String] ): Either[String, Long] =
    in.traverse( line => parsers.line.parseAll( line ).leftMap( err => s"Parse error in $line: ${err.show}" ) )
      .map( Connections( _ ) )
      .flatMap( _.numPaths( "you", "out" ).toRight( "not found" ) )

  override def runBonus( in: Vector[String] ): Either[String, Long] = ???
