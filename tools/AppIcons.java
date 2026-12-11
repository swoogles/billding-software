// Draws a starter icon for a new app with nothing but the JDK: a rounded square in the app's color
// with its initial. Writes icon.svg and the PNGs platform/pwa's WebApp serves (icons/*.png).
//
//   java tools/AppIcons.java <resources folder> '#2f6fdb' 'M'
//
// tools/new-app runs it. To replace the icon with a real one later, edit icon.svg and run
// tools/pwa-icons.mjs (it renders the SVG).
import javax.imageio.ImageIO;
import java.awt.*;
import java.awt.geom.RoundRectangle2D;
import java.awt.image.BufferedImage;
import java.io.File;
import java.nio.file.Files;

public class AppIcons {
  public static void main(String[] args) throws Exception {
    if (args.length != 3) {
      System.err.println("usage: java tools/AppIcons.java <resources folder> '<#rrggbb>' '<letter>'");
      System.exit(2);
    }
    File folder = new File(args[0]);
    Color color = Color.decode(args[1]);
    String letter = args[2].substring(0, 1).toUpperCase();
    File icons = new File(folder, "icons");
    icons.mkdirs();

    Files.writeString(new File(folder, "icon.svg").toPath(),
      "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\">\n"
      + "  <rect width=\"64\" height=\"64\" rx=\"14\" fill=\"" + args[1] + "\"/>\n"
      + "  <text x=\"32\" y=\"44\" text-anchor=\"middle\" font-family=\"-apple-system, Helvetica, Arial, sans-serif\" "
      + "font-size=\"34\" font-weight=\"700\" fill=\"#fff\">" + letter + "</text>\n"
      + "</svg>\n");

    // Rounded and transparent around the corners for browsers; square and full-bleed where the
    // phone crops it (maskable) or shows no transparency (iOS).
    draw(icons, "icon-192.png", 192, color, letter, true, 0);
    draw(icons, "icon-512.png", 512, color, letter, true, 0);
    draw(icons, "maskable-512.png", 512, color, letter, false, 0.1);
    draw(icons, "apple-touch-180.png", 180, color, letter, false, 0);
  }

  private static void draw(File dir, String file, int size, Color color, String letter, boolean rounded, double pad)
      throws Exception {
    BufferedImage img = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB);
    Graphics2D g = img.createGraphics();
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
    g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON);
    g.setColor(color);
    if (rounded) g.fill(new RoundRectangle2D.Double(0, 0, size, size, size * 0.44, size * 0.44));
    else g.fillRect(0, 0, size, size);
    double inner = size * (1 - 2 * pad);
    g.setColor(Color.WHITE);
    g.setFont(new Font(Font.SANS_SERIF, Font.BOLD, (int) (inner * 0.55)));
    FontMetrics m = g.getFontMetrics();
    int x = (size - m.stringWidth(letter)) / 2;
    int y = (size - m.getHeight()) / 2 + m.getAscent();
    g.drawString(letter, x, y);
    g.dispose();
    ImageIO.write(img, "png", new File(dir, file));
  }
}
