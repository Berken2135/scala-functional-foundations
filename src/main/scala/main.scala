
// BASE TRAIT

// 'sealed trait' -> Tüm alt sınıflar aynı dosyada olmak zorunda.
// Hocanın sorabileceği soru:  Neden sealed kullandık? 
// Cevap: Pattern matching'te tüm alt türler bilinsin, güvenli tip kontrolü yapılsın.
sealed trait Shape:

  // Soyut method: Alt sınıflar kendi area hesaplamasını yapmak zorunda.
  // Hocanın sorusu:  Neden area'yı abstract bıraktık? 
  // Cevap: Her şeklin alan formülü farklıdır.
  def area: Double

  // Concrete method: Varsayılan bir açıklama sağlar.
  // Hocanın sorusu:  Neden abstract değil de gövdeli method kullandık? 
  // Cevap: Ortak bir default description sağlamak için.
  def description: String =  "A shape" // her şeklin kendi açıklmasını döndürür





// TRAIT SCALABLE

// Trait -> sınıfların ortak davranışlarını tanımlamak için kullanılır.
// Hocanın sorusu:  Trait ile abstract class arasındaki fark nedir? 
// Cevap: Trait birden fazla mirasa izin verir.
trait Scalable:

  // shape'lerin boyutlarını ölçeklemek için abstract method.
  // Hocanın sorusu:  Neden burada gövde yok? 
  // Cevap: Her şeklin farklı bir scale davranışı vardır.
  def scale(factor: Double): Unit//bir şekliin belli bir oranda büyltüp küçültmesini sağlar



// CIRCLE CLASS

// Circle hem Shape hem de Scalable davranışına sahiptir.
// Hocanın sorusu:  Class Circle neden sealed değil? 
// Cevap: sealed üstteki trait’te kullanılır, class'ta gerekmez.
class Circle(private var radius: Double) extends Shape with Scalable:

  // protected method -> sadece Circle ve alt sınıflar erişebilir.
  // Hocanın sorusu:  Neden protected yaptık? 
  // Cevap: Dışarıdan görünmesini istemiyoruz ama alt sınıflar için gerekli olabilir.
  protected def diameter: Double = radius * 2 //özel diameter hesaplar dairenin çağını hesaplar

//1-)neden görünmesini istemiyoruz? çünkü sınıfın dışında sunulması gerekn bir bilgi değildir

  // area override -> Circle’ın kendi alan hesaplaması.
  override def area: Double =
    math.Pi * radius * radius//circle alan formülünü tanımlar


  // description override -> Circle’a özel açıklama.
  override def description: String =
    s"Circle with radius $radius (diameter = $diameter)"

  // scale override -> radius’u ölçekler.
  // Hocanın sorusu:  Neden var radius var ve *= yapabiliyoruz? 
  // Cevap: Çünkü var mutable’dır.
  override def scale(factor: Double): Unit = //raidusu verilen faktörle çarpar
    radius = radius * factor



// RECTANGLE CLASS

// Rectangle iki boyutlu bir şekildir: width ve height içerir.
// private var -> scale işlemi sırasında güncelleneceği için mutable olmalı
// Hocanın sorusu: “Neden var kullandık?” -> Çünkü ölçekleme width ve height’ı değiştirir.
class Rectangle(private var width: Double, private var height: Double)
  extends Shape with Scalable:

  // protected perimeter metodu dışarıdan görünmez.
  // Hocanın sorusu: “Neden protected?” -> Alt sınıflar kullanabilir ama dış dünya kullanamaz.
  protected def perimeter: Double = 2 * (width + height) //dikdörtgenin çevresini hesaplar

  // Alan hesaplaması (override -> Shape içindeki abstract area'yı dolduruyoruz)
  override def area: Double =
    width * height

  // Kendine özgü açıklama (description override ediyor)
  // Şeklin boyutlarını ve çevresini gösteriyoruz.
  override def description: String =
    s"Rectangle $width x $height (perimeter = $perimeter)"

  // scale -> width ve height değerlerini factor kadar çarparak büyütür/küçültür.
  // Hocanın sorusu: “width *= factor neden çalışıyor?” -> Çünkü width var olarak tanımlandı.
  override def scale(factor: Double): Unit =
    width *= factor
    height *= factor



// TRIANGLE CLASS

// Triangle base ve height parametrelerine sahiptir.
// private var -> scale sırasında değişeceği için mutable olmalıdır
class Triangle(private var base: Double, private var height: Double)
  extends Shape with Scalable:

  // Alan hesaplaması (üçgen alan formülü: 1/2 * base * height)
  // Hocanın sorusu: “area neden override?” -> Çünkü Shape'te abstract method vardı.
  override def area: Double =
    0.5 * base * height

  // Triangle’a özgü açıklama
  override def description: String =
    s"Triangle base = $base, height = $height"

  // Ölçekleme işlemi: base ve height faktör kadar çarpılır
  // Hocanın sorusu: “base *= factor neden hata vermiyor?” -> Çünkü var.
  override def scale(factor: Double): Unit = //taban e yükseklik verilen faktörle çarpılır
    base *= factor
    height *= factor




// MIXIN TRAIT: COLORABLE

// Hocanın sorusu:  Neden Option[String] kullanıyoruz? 
// Cevap: Çünkü renk olmayabilir. (None durumu)
trait Colorable:

  // mutable color field
  var color: Option[String] = None //renk bilgisini tuttar

  def setColor(c: String): Unit =
    color = Some(c)

  // colorDescription -> renkle ilgili açıklama döndürür.
  def colorDescription: String =
    color match
      case Some(c) => s"Color: $c"
      case None    => "No color"




// COLORCIRCLE CLASS

// Circle + Colorable -> Hem şekil hem de renklendirilebilir.
class ColorCircle(radius: Double)
  extends Circle(radius) with Colorable




//describeShapes FUNCTION

//Polymorphism + Pattern Matching örneği
//Hocanın sorusu: Neden match kullanıyoruz?
//Cevap: Sadece Colorable olan objelerde renk bilgisi var.
def describeShapes(shapes: List[Shape]): Unit =
  shapes.foreach { shape =>

    //Shape’in kendi açıklaması
    println(shape.description)

    //Alanı
    println(s"Area: ${shape.area}")

    //Eğer Colorable ise renk açıklamasını yaz
    shape match
      case c: Colorable =>
        println(c.colorDescription)
      case _ =>
        println("no color info")

    println("---")
  }


//EXERCISE 2: totalArea FUNCTION

//Hocanın sorusu:  Neden foldLeft kullanıyoruz?
//Cevap: Listeyi fonksiyonel şekilde dolaşıp toplam almak için.

//Tüm şekillerin alanlarının toplamını hesaplar.
def totalArea(shapes: List[Shape]): Double =
  shapes.foldLeft(0.0) { (acc, shape) =>
    acc + shape.area
  }
//Alternatif pattern: shapes.map(_.area).sum  (ama foldLeft daha öğretici)





//EXERCISE 3: totalColored FUNCTION

//Hocanın sorusu: Neden pattern matching gerekli?
//Cevap: Çünkü sadece Colorable trait’ini mix eden objelerde color alanı vardır.
//eğer renkliyse 1 yazar değilse 0 yazar

// Colorable olan şekilleri sayar.
def totalColored(shapes: List[Shape]): Int =
  shapes.count {
    case c: Colorable => true
    case _            => false
  }




// MAIN METHOD
@main def testShapes(): Unit =

  // 4 farklı şekil oluşturuyoruz.
  val c = new Circle(5)
  val r = new Rectangle(3, 4)
  val t = new Triangle(6, 2)
  val cc = new ColorCircle(2)

  //ColorCircle nesnesinin rengini ayarlıyoruz.
  cc.setColor("red")

  //Hepsini Shape tipinin listesinde topluyoruz -> Polymorphism
  val shapes: List[Shape] = List(c, r, t, cc)

  //describe shapes fonksiyonunu çağırıyoruz
  println("Descriptions:\n")
  describeShapes(shapes)

  //totalArea sonuç
  println(s"Total area of all shapes = ${totalArea(shapes)}")

  //totalColored sonuç
  println(s"Total colored shapes = ${totalColored(shapes)}")


//şekli her seferinde tanımladık çünkü ödevde isteniyor ve şekil hakkında bilgi vermek iyi