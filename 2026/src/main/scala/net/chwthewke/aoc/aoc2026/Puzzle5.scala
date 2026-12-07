package net.chwthewke.aoc
package aoc2026

import cats.Show
import cats.data.NonEmptyList
import cats.syntax.all.*

import scala.annotation.tailrec

object Puzzle5 extends Puzzle( 5, Shell.either.reads( Shell.Read.Trimmed ).returns[Long] ):
  enum Key:
    case Oct
    case Bksp
    case App( n: Long, b: Long )
    case Mul( n: Long )
    case Div( n: Long )
    case Sub( from: String, to: String )

  object Key:
    val oct: Key                             = Oct
    val bksp: Key                            = Bksp
    def app( s: String ): Option[Key]        = s.toLongOption.map( l => App( l, BigInt( 10 ).pow( s.length ).toLong ) )
    def mul( s: String ): Option[Key]        = s.toLongOption.map( Mul( _ ) )
    def div( s: String ): Option[Key]        = s.toLongOption.map( Div( _ ) )
    def sub( from: String, to: String ): Key = Sub( from, to )

    given Show[Key] =
      Show.show:
        case Key.Oct         => "[oct]"
        case Key.Bksp        => "[bksp]"
        case Key.App( n, _ ) => s"[$n]"
        case Key.Mul( n )    => s"[*$n]"
        case Key.Div( n )    => s"[/$n]"
        case Key.Sub( a, b ) => s"[$a->$b]"

  object parsers:
    import cats.parse.*
    val lb: Parser[Unit]        = Parser.char( '[' )
    val rb: Parser[Unit]        = Parser.char( ']' )
    val keyContent: Parser[Key] =
      Parser.string( "oct" ).as( Key.oct ) |
        Parser.string( "bksp" ).as( Key.bksp ) |
        ( Parser.char( '*' ) *> Numbers.nonNegativeIntString ).mapFilter( Key.mul ) |
        ( Parser.char( '/' ) *> Numbers.nonNegativeIntString ).mapFilter( Key.div ) |
        ( Numbers.nonNegativeIntString, Parser.string( "->" ) *> Numbers.nonNegativeIntString )
          .mapN( Key.sub )
          .backtrack |
        Numbers.nonNegativeIntString.mapFilter( Key.app )
    val key: Parser[Key]                = lb *> keyContent <* rb
    val keys: Parser[NonEmptyList[Key]] = key.repSep( Rfc5234.wsp.rep )

  def eval( v: Long, op: Key ): Long =
    op match
      case Key.Oct             => v.toOctalString.toLong
      case Key.Bksp            => v / 10
      case Key.App( n, b )     => v * b + n
      case Key.Mul( n )        => v * n
      case Key.Div( n )        => v / n
      case Key.Sub( from, to ) => v.toString.replaceAll( from, to ).toLong

  def evals( keys: List[Key], stop: ( Long, List[Key] ) => Boolean ): Set[Long] =
    @tailrec
    def loop( acc: Map[Long, List[Key]], open: List[( Long, List[Key] )] ): Set[Long] =
      open match
        case Nil           => acc.keySet
        case ( v, p ) :: t =>
          if ( acc.contains( v ) ) loop( acc, t )
          else
            // println( s"$v: " + p.foldRight( "" )( ( k, acc ) => show"$acc$k" ) )
            val next = keys.map( k => ( eval( v, k ), k :: p ) ).filterNot { case ( v, p ) => stop( v, p ) }
            loop( acc.updated( v, p ), open ++ next )

    loop( Map.empty, ( 0L, Nil ) :: Nil )

  def evalsShort( keys: List[Key], length: Int ): Set[Long] = evals( keys, ( _, p ) => p.length > length )

  def runWith( in: String )( f: List[Key] => Set[Long] ): Either[String, Long] =
    parsers.keys
      .parseAll( in )
      .leftMap( _.show )
      .map( keys => f( keys.toList ).sum )

  override def run( in: String ): Either[String, Long] =
    runWith( in )( evalsShort( _, 3 ) )

  def evalsAll( keys: List[Key], displayWidth: Int ): Set[Long] =
    val bound: Long = BigInt( 10 ).pow( displayWidth ).toLong
    evals( keys, ( v, _ ) => v >= bound )

  override def runBonus( in: String ): Either[String, Long] =
    runWith( in )( evalsAll( _, 4 ) )
