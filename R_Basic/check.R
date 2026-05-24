cat("Версия R:", R.version.string, "\n")
cat("Путь установки R:", R.home(), "\n")
cat("Пути к библиотекам:\n")
print(.libPaths())
cat("Путь к httpgd:", system.file(package = "httpgd"), "\n")

cat("Путь к ~:", getwd(), "\n")
setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/minilabs/R_Basic")
cat("Новый путь к ~:", getwd(), "\n")
