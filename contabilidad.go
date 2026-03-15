// José Antonio Matuz 6N
// Analizador Semántico en Go — Sistema Contable
//
// Uso:
//
//	go run contabilidad.go            → inicia servidor en http://localhost:8080

package main

import (
	"bufio"
	"encoding/json"
	"fmt"
	"net/http"
	"os"
	"regexp"
	"strings"
)

// ============================================================
// ESTRUCTURAS
// ============================================================

type Simbolo struct {
	Tipo  string
	Linea int
}

type ErrorSem struct {
	Linea int
	Msg   string
}

// ============================================================
// ESTADO GLOBAL
// ============================================================

var tablaSimbolos map[string]Simbolo
var errores []ErrorSem

// ============================================================
// CONSTANTES / SETS
// ============================================================

// Tipos permitidos en el sistema contable
var tiposValidos = map[string]bool{
	"monto":    true, // Valor monetario
	"tasa":     true, // Porcentaje o tasa de interés
	"balance":  true, // Balance de cuenta
	"entero":   true, // Cantidades simples
	"decimal":  true, // Factores simples
	"booleano": true, // Lógica
}

var keywords = map[string]bool{
	"for": true, "while": true, "if": true, "else": true, "elif": true,
	"do": true, "print": true, "return": true, "break": true, "continue": true,
	"null": true, "true": true, "false": true,
	"monto": true, "tasa": true, "balance": true, "entero": true, "decimal": true, "booleano": true,
	"in": true, "range": true,
}

// ============================================================
// EXPRESIONES REGULARES
// ============================================================

var (
	reIdent      = regexp.MustCompile(`^[a-zA-Z_][a-zA-Z0-9_]*$`)
	reIdentAll   = regexp.MustCompile(`[a-zA-Z_][a-zA-Z0-9_]*`)
	reDecl       = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*=\s*(monto|tasa|balance|entero|decimal|booleano)\s*$`)
	reFor        = regexp.MustCompile(`^for\s*\(\s*([^;]+);\s*([^;]+);\s*([^)]+)\s*\)\s*\{?`)
	reIncrPP     = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)(\+\+|--)$`)
	reIncrComp   = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*([+\-*/]=)\s*(.+)$`)
	reIncrAssign = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*=\s*(.+)$`)
	rePP         = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)(\+\+|--)$`)
	reCompound   = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*([+\-*/]=)\s*(.+)$`)
	reAssign     = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*=\s*(.+)$`)
	rePrint      = regexp.MustCompile(`^print\s*\((.+)\)\s*;?$`)
	reCond       = regexp.MustCompile(`^(if|while|elif)\s*\((.+)\)\s*\{?$`)
	reInt        = regexp.MustCompile(`^-?\d+$`)
	reFloat      = regexp.MustCompile(`^-?\d+\.\d+$`)
	reStrLit     = regexp.MustCompile(`"[^"]*"|'[^']*'`)
	// Operadores
	reOpsLogicos = regexp.MustCompile(`(&&|\|\||!)`)
	reOpsArit    = regexp.MustCompile(`[\+\-\*\/]`)
)

// ============================================================
// UTILIDADES
// ============================================================

func esIdentificador(tok string) bool {
	return reIdent.MatchString(tok) && !keywords[tok]
}

// extraerVars devuelve identificadores de usuario únicos en una expresión.
func extraerVars(expr string) []string {
	expr = strings.Split(expr, "//")[0]         // Ignorar comentarios
	expr = reStrLit.ReplaceAllString(expr, " ") // Ignorar contenido de strings para no leer variables dentro
	matches := reIdentAll.FindAllString(expr, -1)
	seen := map[string]bool{}
	var result []string
	for _, m := range matches {
		if esIdentificador(m) && !seen[m] {
			seen[m] = true
			result = append(result, m)
		}
	}
	return result
}

// inferirTipoLiteral devuelve el tipo de un literal simple o "" si no aplica.
func inferirTipoLiteral(valor string) string {
	if reInt.MatchString(valor) {
		return "entero"
	}
	if reFloat.MatchString(valor) {
		return "decimal"
	}
	if valor == "true" || valor == "false" {
		return "booleano"
	}
	return ""
}

// obtenerTipoRetornoOperacion define las reglas de negocio contables
func obtenerTipoRetornoOperacion(t1, op, t2 string) (string, error) {
	// Reglas de compatibilidad

	// 1. Operaciones idénticas básicas
	if t1 == t2 {
		if op == "+" || op == "-" {
			return t1, nil
		}
		if op == "*" || op == "/" {
			if t1 == "entero" || t1 == "decimal" {
				return t1, nil
			}
			// Multiplicar dos montos o tasas entre sí puede ser ambiguo (monto²?),
			// pero para simplificar: monto * monto = error, tasa * tasa = error.
			// Excepto tal vez tasa * tasa (interes compuesto aprox), pero strict:
			return "", fmt.Errorf("operación '%s' entre dos '%s' no produce un resultado semántico claro", op, t1)
		}
	}

	// 2. Montos y Escalares (Enteros/Decimales)
	if (t1 == "monto" && (t2 == "entero" || t2 == "decimal")) ||
		(t2 == "monto" && (t1 == "entero" || t1 == "decimal")) {
		if op == "*" || op == "/" {
			return "monto", nil
		}
		return "", fmt.Errorf("no se puede sumar/restar un escalar a un monto")
	}

	// 3. Montos y Tasas
	if (t1 == "monto" && t2 == "tasa") || (t2 == "monto" && t1 == "tasa") {
		if op == "*" {
			return "monto", nil // Monto * Tasa = Monto (impuesto calculado)
		}
		if op == "+" || op == "-" {
			return "", fmt.Errorf("no se puede sumar/restar una Tasa directamente a un Monto (requiere conversión)")
		}
	}

	// 4. Balances y Montos
	if (t1 == "balance" && t2 == "monto") || (t2 == "balance" && t1 == "monto") {
		if op == "+" || op == "-" {
			return "balance", nil // Actualizar balance
		}
		return "", fmt.Errorf("operación inválida entre balance y monto (solo +/-)")
	}

	return "", fmt.Errorf("tipos incompatibles para '%s': %s y %s", op, t1, t2)
}

// ============================================================
// VERIFICACIONES SEMÁNTICAS
// ============================================================

func registrarError(linea int, msg string) {
	for _, e := range errores {
		if e.Linea == linea && e.Msg == msg {
			return
		}
	}
	errores = append(errores, ErrorSem{linea, msg})
}

func obtenerTipoExpr(expr string, numLinea int) string {
	expr = strings.TrimSpace(expr)

	// Literal
	if t := inferirTipoLiteral(expr); t != "" {
		return t
	}

	// Identificador
	if esIdentificador(expr) {
		if s, ok := tablaSimbolos[expr]; ok {
			return s.Tipo
		}
		registrarError(numLinea, fmt.Sprintf("Variable no declarada: '%s'", expr))
		return "desconocido" // para evitar cascada de errores, tratamos como placeholder
	}

	// Expresión binaria simple (solo soporta 1 operador por ahora para la demo)
	// Busca operadores +, -, *, /
	// Limitación: No respeta precedencia compleja ni parentesis anidados en esta versión simple regex

	// Intentar separar por operadores.
	// Nota: Esto es muy básico. Para un parser real se necesitaría un árbol.
	// Aquí buscamos el primer operador split.

	for _, op := range []string{"+", "-", "*", "/"} {
		idx := strings.Index(expr, op)
		if idx > 0 { // Operador en medio
			lhs := expr[:idx]
			rhs := expr[idx+1:]
			t1 := obtenerTipoExpr(lhs, numLinea)
			t2 := obtenerTipoExpr(rhs, numLinea)

			if t1 == "desconocido" || t2 == "desconocido" {
				return "desconocido"
			}

			res, err := obtenerTipoRetornoOperacion(t1, op, t2)
			if err != nil {
				registrarError(numLinea, err.Error())
				return "error"
			}
			return res
		}
	}

	return "desconocido"
}

func chequearUso(nombre string, numLinea int) bool {
	if !esIdentificador(nombre) {
		return true
	}
	if _, ok := tablaSimbolos[nombre]; !ok {
		registrarError(numLinea, fmt.Sprintf("Variable '%s' no está declarada", nombre))
		return false
	}
	return true
}

func chequearCondicion(expr string, numLinea int) {
	// Verificar que variables existan
	for _, v := range extraerVars(expr) {
		chequearUso(v, numLinea)
	}

	// Verificar regla: No operadores lógicos sobre montos/balances
	// Esto es una heurística simple buscando operadores lógicos && ||
	// y verificando si hay variables de tipo monto/balance involucradas
	if reOpsLogicos.MatchString(expr) {
		vars := extraerVars(expr)
		for _, v := range vars {
			if s, ok := tablaSimbolos[v]; ok {
				if s.Tipo == "monto" || s.Tipo == "balance" {
					registrarError(numLinea, fmt.Sprintf("Operación lógica inválida sobre tipo financiero '%s' (%s). Carece de sentido contable.", v, s.Tipo))
				}
			}
		}
	}
}

func chequearAsignacion(varName, valorExpr string, numLinea int) {
	sim, ok := tablaSimbolos[varName]
	if !ok {
		return
	}
	tipoVar := sim.Tipo

	// Analizar tipo resultante de la derecha
	tipoRHS := obtenerTipoExpr(valorExpr, numLinea)

	if tipoRHS == "desconocido" || tipoRHS == "error" {
		// Error ya registrado en obtenerTipoExpr
		return
	}

	// Validar asignación
	if tipoVar != tipoRHS {
		// Regla de flexibilidad para literales:
		// Permitir asignar literales numéricos (entero/decimal) a variables financieras
		esFinanciera := (tipoVar == "monto" || tipoVar == "tasa" || tipoVar == "balance")
		esLiteralNum := (tipoRHS == "entero" || tipoRHS == "decimal")

		if esFinanciera && esLiteralNum {
			return // Asignación válida (ej: monto = 100.50)
		}

		registrarError(numLinea, fmt.Sprintf(
			"Asignación inválida: Se espera '%s' (var '%s') pero la expresión resulta en '%s'",
			tipoVar, varName, tipoRHS))
	}
}

// ============================================================
// ANÁLISIS PRINCIPAL
// ============================================================

func analizar(codigo string) ([]string, []string) {
	tablaSimbolos = map[string]Simbolo{}
	errores = []ErrorSem{}

	rawLineas := strings.Split(codigo, "\n")
	lineas := make([]string, len(rawLineas))
	for i, l := range rawLineas {
		lineas[i] = strings.TrimSpace(l)
	}

	tipoLinea := make([]string, len(lineas))

	// ===========================================================
	// FASE 1 — Construir tabla de símbolos
	// ===========================================================
	for idx, linea := range lineas {
		// Eliminar comentarios //
		if commentIdx := strings.Index(linea, "//"); commentIdx != -1 {
			linea = strings.TrimSpace(linea[:commentIdx])
		}

		m := reDecl.FindStringSubmatch(linea)
		if m != nil {
			varName := m[1]
			varTipo := m[2]

			if sim, exists := tablaSimbolos[varName]; exists {
				registrarError(idx+1, fmt.Sprintf(
					"Variable '%s' ya fue declarada en la línea %d", varName, sim.Linea))
			} else {
				tablaSimbolos[varName] = Simbolo{varTipo, idx + 1}
			}
			tipoLinea[idx] = "declaracion"
		}
	}

	// ===========================================================
	// FASE 2 — Verificación semántica
	// ===========================================================
	for idx, linea := range lineas {
		numLinea := idx + 1
		// Ignorar vacías o llaves
		if linea == "" || linea == "{" || linea == "}" || strings.HasPrefix(linea, "//") {
			tipoLinea[idx] = "bloque"
			continue
		}
		if tipoLinea[idx] == "declaracion" {
			continue
		}

		// Limpieza de comentarios inline
		if commentIdx := strings.Index(linea, "//"); commentIdx != -1 {
			linea = strings.TrimSpace(linea[:commentIdx])
		}

		// Preparar línea para regex de control (ignorar cuerpo del bloque tras '{')
		lineaControl := linea
		if idxBrace := strings.Index(linea, "{"); idxBrace != -1 {
			lineaControl = strings.TrimSpace(linea[:idxBrace])
		}

		// ── for(init; condicion; incremento) ───────────────────
		if m := reFor.FindStringSubmatch(lineaControl); m != nil {
			tipoLinea[idx] = "for"
			// Análisis simplificado del for: chequear variables usadas
			for _, v := range extraerVars(linea) { // chequeamos toda la línea original para uso de vars
				chequearUso(v, numLinea)
			}
			continue
		}

		// ── print(...) ───────────────────────────────────────────
		if m := rePrint.FindStringSubmatch(linea); m != nil {
			tipoLinea[idx] = "print"
			for _, v := range extraerVars(m[1]) {
				chequearUso(v, numLinea)
			}
			continue
		}

		// ├── if / while / elif ────────────────────────────────────
		if m := reCond.FindStringSubmatch(linea); m != nil {
			tipoLinea[idx] = m[1]
			chequearCondicion(m[2], numLinea)
			continue
		} else if strings.Index(linea, "{") != -1 {
			// Intento de fallback: Si no matcheó pero tiene llave, probar recortando
			lineaControl := strings.TrimSpace(linea[:strings.Index(linea, "{")])
			if m := reCond.FindStringSubmatch(lineaControl); m != nil {
				tipoLinea[idx] = m[1]
				chequearCondicion(m[2], numLinea)
				// Chequear uso de variables en el resto de la línea (cuerpo inline)
				varsTotal := extraerVars(linea)
				for _, v := range varsTotal {
					chequearUso(v, numLinea)
				}
				continue
			}
		}

		// ── var = expr ───────────────────────────────────────────
		if m := reAssign.FindStringSubmatch(linea); m != nil {
			lhs := m[1]
			rhs := m[2]

			// Si es declaración con inicialización "x = tipo", ya se manejó en fase 1
			if keywords[rhs] {
				continue
			}

			tipoLinea[idx] = "asignacion"
			chequearUso(lhs, numLinea)
			chequearAsignacion(lhs, rhs, numLinea)
			continue
		}

		// ── var += expr, etc ─────────────────────────────────────
		if m := reCompound.FindStringSubmatch(linea); m != nil {
			tipoLinea[idx] = "operacion"
			lhs := m[1]
			// op := m[2]
			rhs := m[3]

			chequearUso(lhs, numLinea)
			// Chequeamos como si fuera asignación expandida: lhs = lhs op rhs
			// Para simplificar, verificamos compatibilidad de rhs con lhs
			// (asumiendo que lhs += rhs implica lhs y rhs compatibles para sumar)

			t1 := obtenerTipoExpr(lhs, numLinea)
			t2 := obtenerTipoExpr(rhs, numLinea)

			if t1 != "desconocido" && t2 != "desconocido" && t1 != "error" && t2 != "error" {
				// Simular la operación
				opSimple := string(m[2][0]) // Tomar el '+' de '+='
				_, err := obtenerTipoRetornoOperacion(t1, opSimple, t2)
				if err != nil {
					registrarError(numLinea, fmt.Sprintf("Operación compuesta inválida: %v", err))
				}
			}

			continue
		}

		tipoLinea[idx] = "otro"
		for _, v := range extraerVars(linea) {
			chequearUso(v, numLinea)
		}
	}

	return lineas, tipoLinea
}

// ============================================================
// IMPRESIÓN DE RESULTADOS Y HANDLERS WEB
// ============================================================
// (Reutilización de código de presentación con adaptaciones menores)

const (
	Reset = "\033[0m"
	Bold  = "\033[1m"
	Red   = "\033[31m"
	Green = "\033[32m"
	Gray  = "\033[90m"
)

func sep(ch string, n int) string { return strings.Repeat(ch, n) }

func imprimirResultados(lineas, tipoLinea []string) {
	fmt.Println()
	fmt.Println(Bold + "===  TABLA DE SIMBOLOS (CONTABILIDAD)  ===" + Reset)
	if len(tablaSimbolos) == 0 {
		fmt.Println(Gray + "  (no se declaró ninguna variable)" + Reset)
	} else {
		fmt.Printf("  %-20s %-10s %s\n", "Variable", "Tipo", "Línea")
		fmt.Println("  " + sep("-", 42))
		for nombre, s := range tablaSimbolos {
			fmt.Printf("  %-20s %-10s %d\n", nombre, s.Tipo, s.Linea)
		}
	}
	fmt.Println()

	fmt.Println(Bold + "===  VALIDACION DE REGLAS CONTABLES  ===" + Reset)
	if len(errores) == 0 {
		fmt.Println(Green + "  ✓ Coherencia financiera correcta." + Reset)
	} else {
		fmt.Printf("  %-8s %s\n", "Línea", "Error Semántico / Regla de Negocio")
		fmt.Println("  " + sep("-", 70))
		for _, e := range errores {
			fmt.Printf("  "+Red+"%-8d"+Reset+" %s\n", e.Linea, e.Msg)
		}
	}
	fmt.Println()
}

type SimboloJSON struct {
	Nombre string `json:"nombre"`
	Tipo   string `json:"tipo"`
	Linea  int    `json:"linea"`
}

type LineaJSON struct {
	Num     int      `json:"num"`
	Codigo  string   `json:"codigo"`
	Tipo    string   `json:"tipo"`
	Errores []string `json:"errores"`
}

type RespuestaJSON struct {
	Simbolos []SimboloJSON `json:"simbolos"`
	Errores  []ErrorSem    `json:"errores"`
	Lineas   []LineaJSON   `json:"lineas"`
}

func handlerIndex(w http.ResponseWriter, r *http.Request) {
	w.Header().Set("Content-Type", "text/html; charset=utf-8")
	fmt.Fprint(w, paginaHTML)
}

func handlerAnalizar(w http.ResponseWriter, r *http.Request) {
	if r.Method != http.MethodPost {
		http.Error(w, "Método no permitido", http.StatusMethodNotAllowed)
		return
	}
	var body struct {
		Codigo string `json:"codigo"`
	}
	if err := json.NewDecoder(r.Body).Decode(&body); err != nil {
		http.Error(w, "JSON inválido", http.StatusBadRequest)
		return
	}
	lineas, tipoLinea := analizar(body.Codigo)
	resp := RespuestaJSON{}
	for nombre, s := range tablaSimbolos {
		resp.Simbolos = append(resp.Simbolos, SimboloJSON{nombre, s.Tipo, s.Linea})
	}
	resp.Errores = errores
	for idx, linea := range lineas {
		numLinea := idx + 1
		var errLinea []string
		for _, e := range errores {
			if e.Linea == numLinea {
				errLinea = append(errLinea, e.Msg)
			}
		}
		resp.Lineas = append(resp.Lineas, LineaJSON{numLinea, linea, tipoLinea[idx], errLinea})
	}
	w.Header().Set("Content-Type", "application/json")
	json.NewEncoder(w).Encode(resp)
}

const paginaHTML = `<!DOCTYPE html>
<html lang="es">
<head>
  <meta charset="UTF-8">
  <title>Analizador Semántico Contable</title>
  <style>
    body { font-family: 'Segoe UI', sans-serif; margin: 20px; background: #fdfdfd; color: #333; }
    h1 { color: #2c3e50; }
    textarea {
      width: 70%; height: 200px; font-family: 'Consolas', monospace; font-size: 14px;
      padding: 10px; border: 1px solid #bdc3c7; border-radius: 4px; background: #fafafa;
    }
    button {
      margin-top: 10px; padding: 10px 20px; cursor: pointer;
      font-size: 14px; background-color: #27ae60; color: white;
      border: none; border-radius: 4px; font-weight: bold;
    }
    button:hover { background-color: #219150; }
    #resultado { margin-top: 30px; }
    table { border-collapse: collapse; margin-bottom: 20px; width: 70%; box-shadow: 0 1px 3px rgba(0,0,0,0.1); }
    th, td { border: 1px solid #ecf0f1; padding: 8px 12px; text-align: left; }
    th { background-color: #f7f9f9; color: #7f8c8d; font-weight: 600; }
    .seccion-titulo { font-weight: bold; font-size: 18px; margin: 25px 0 10px 0; color: #2c3e50; border-bottom: 2px solid #27ae60; display: inline-block; padding-bottom: 4px; }
    .msg-error { color: #e74c3c; font-weight: bold; }
    .badge { padding: 3px 6px; border-radius: 3px; font-size: 11px; color: white; font-weight: bold; }
    .bg-monto { background: #2980b9; }
    .bg-tasa { background: #f39c12; }
    .bg-balance { background: #8e44ad; }
    .bg-ok { background: #27ae60; }
    .bg-err { background: #c0392b; }
    .hint { border-left: 3px solid #3498db; padding-left: 10px; color: #555; background: #ebf5fb; padding: 10px; width: 68%; }
  </style>
</head>
<body>
  <h1>Sistema de Validación Contable</h1>
  <div class="hint">
    <p><strong>Reglas de Negocio:</strong></p>
    <ul>
      <li>Tipos: <code>monto</code>, <code>tasa</code>, <code>balance</code>, <code>entero</code>, <code>decimal</code>.</li>
      <li>Declaración: <code>saldos = balance</code></li>
      <li><code>monto</code> + <code>tasa</code> ➔ <span style="color:red">Error</span> (incompatible)</li>
      <li><code>monto</code> * <code>tasa</code> ➔ <code>monto</code> (Ok)</li>
      <li>Lógica (&&, ||) sobre dineros ➔ <span style="color:red">Error</span></li>
    </ul>
  </div>
  <br>
  <textarea id="input">// Declaración de variables financieras
subtotal     = monto
tasa_iva     = tasa
total_iva    = monto
saldo_cuenta = balance

// Asignación de valores (literales permitidos)
subtotal     = 1500.00
tasa_iva     = 0.16
saldo_cuenta = 5000.00

// --- OPERACIÓN VÁLIDA ---
// Monto * Tasa = Monto (Cálculo de impuestos)
total_iva = subtotal * tasa_iva

// --- OPERACIÓN VÁLIDA ---
// Balance + Monto = Balance (Abono a cuenta)
saldo_cuenta = saldo_cuenta + total_iva

// --- ERROR SEMÁNTICO (Descomentar para probar) ---
// Sumar Monto + Tasa es inválido financieramente
// error_logico = subtotal + tasa_iva

// --- ERROR LÓGICO (Descomentar para probar) ---
// Operadores lógicos (&&, ||) no tienen sentido en dinero
// if (subtotal && total_iva) { print("error") }
</textarea>
  <br>
  <button onclick="analizar()">Validar Reglas</button>
  <div id="resultado"></div>

  <script>
    async function analizar() {
      const codigo = document.getElementById('input').value;
      const res = await fetch('/analizar', {
        method: 'POST', body: JSON.stringify({ codigo })
      });
      const data = await res.json();
      mostrar(data);
    }
    function mostrar(data) {
      const div = document.getElementById('resultado');
      let html = '';
      
      html += '<div class="seccion-titulo">Tabla de Variables</div>';
      if(data.simbolos && data.simbolos.length > 0){
        html += '<table><thead><tr><th>Variable</th><th>Tipo</th><th>Línea</th></tr></thead><tbody>';
        data.simbolos.forEach(s => {
          let color = s.tipo === 'monto' ? 'bg-monto' : (s.tipo === 'tasa' ? 'bg-tasa' : (s.tipo === 'balance'? 'bg-balance':''));
          html += '<tr><td>'+s.nombre+'</td><td><span class="badge '+color+'">'+s.tipo+'</span></td><td>'+s.linea+'</td></tr>';
        });
        html += '</tbody></table>';
      } else { html += '<p>Sin variables.</p>'; }

      html += '<div class="seccion-titulo">Reporte de Validación</div>';
      if (!data.errores || data.errores.length === 0) {
        html += '<p style="color:#27ae60; font-weight:bold; font-size:1.2em;">✓ Operaciones Válidas</p>';
      } else {
        html += '<table><thead><tr><th>Línea</th><th>Inconsistencia</th></tr></thead><tbody>';
        data.errores.forEach(e => {
          html += '<tr><td>'+e.Linea+'</td><td class="msg-error">'+e.Msg+'</td></tr>';
        });
        html += '</tbody></table>';
      }
      div.innerHTML = html;
    }
  </script>
</body>
</html>`

func main() {
	if len(os.Args) > 1 && os.Args[1] == "-cli" {
		// Modo CLI simplificado para pruebas
		scanner := bufio.NewScanner(os.Stdin)
		var sb strings.Builder
		if len(os.Args) > 2 {
			b, _ := os.ReadFile(os.Args[2])
			sb.Write(b)
		} else {
			fmt.Println("Ingrese código (Ctrl+Z/D para terminar):")
			for scanner.Scan() {
				sb.WriteString(scanner.Text() + "\n")
			}
		}
		analizar(sb.String())
		imprimirResultados(analizar(sb.String()))
		return
	}

	fmt.Println("Servidor Contable iniciado en http://localhost:8080")
	http.HandleFunc("/", handlerIndex)
	http.HandleFunc("/analizar", handlerAnalizar)
	http.ListenAndServe(":8080", nil)
}
