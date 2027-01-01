package {{name}}

import android.app.Activity
import android.os.Bundle
import android.widget.TextView

class MainActivity extends Activity:
  override def onCreate(state: Bundle): Unit =
    super.onCreate(state)
    val greeting = TextView(this)
    greeting.setText("Hello, world!")
    setContentView(greeting)
