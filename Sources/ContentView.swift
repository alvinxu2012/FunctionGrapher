import SwiftUI

// MARK: - 數學表達式解析與求值引擎
struct MathEvaluator {
    enum Token {
        case number(Double)
        case variable
        case op(String)
        case funcName(String)
        case leftParen
        case rightParen
    }

    static func evaluate(_ expression: String, x: Double) -> Double? {
        let cleaned = expression
            .lowercased()
            .replacingOccurrences(of: " ", with: "")
            .replacingOccurrences(of: "π", with: "pi")
        guard !cleaned.isEmpty else { return nil }
        guard let tokens = tokenize(cleaned) else { return nil }
        let expanded = insertImplicitMultiplication(tokens)
        guard let rpn = shuntingYard(expanded) else { return nil }
        return evalRPN(rpn, x: x)
    }

    private static func tokenize(_ expr: String) -> [Token]? {
        var tokens: [Token] = []
        let chars = Array(expr)
        var i = 0

        while i < chars.count {
            let c = chars[i]

            if c.isNumber || c == "." {
                var numStr = ""
                var dotCount = 0
                while i < chars.count && (chars[i].isNumber || chars[i] == ".") {
                    if chars[i] == "." { dotCount += 1 }
                    if dotCount > 1 { return nil }
                    numStr.append(chars[i])
                    i += 1
                }
                guard let val = Double(numStr) else { return nil }
                tokens.append(.number(val))
            } else if c.isLetter {
                var ident = ""
                while i < chars.count && chars[i].isLetter {
                    ident.append(chars[i])
                    i += 1
                }
                if ident == "x" {
                    tokens.append(.variable)
                } else if ident == "pi" {
                    tokens.append(.number(.pi))
                } else if ident == "e" {
                    tokens.append(.number(M_E))
                } else {
                    tokens.append(.funcName(ident))
                }
            } else if "+-*/^".contains(c) {
                // 處理負號（一元減號）
                if c == "-" {
                    let isUnary: Bool
                    if let last = tokens.last {
                        switch last {
                        case .op, .leftParen: isUnary = true
                        default: isUnary = false
                        }
                    } else {
                        isUnary = true
                    }
                    if isUnary {
                        tokens.append(.number(0))
                    }
                }
                tokens.append(.op(String(c)))
                i += 1
            } else if c == "(" {
                tokens.append(.leftParen)
                i += 1
            } else if c == ")" {
                tokens.append(.rightParen)
                i += 1
            } else {
                return nil
            }
        }
        return tokens
    }

    // 支援隱式乘法：例如 2x, 3sin(x), (x+1)(x-1), x^2sin(x)
    private static func insertImplicitMultiplication(_ tokens: [Token]) -> [Token] {
        var result: [Token] = []
        for i in 0..<tokens.count {
            result.append(tokens[i])
            if i + 1 < tokens.count {
                let curr = tokens[i]
                let next = tokens[i + 1]
                let currEndsValue: Bool
                switch curr {
                case .number, .variable, .rightParen: currEndsValue = true
                default: currEndsValue = false
                }
                let nextStartsValue: Bool
                switch next {
                case .number, .variable, .funcName, .leftParen: nextStartsValue = true
                default: nextStartsValue = false
                }
                if currEndsValue && nextStartsValue {
                    result.append(.op("*"))
                }
            }
        }
        return result
    }

    private static func precedence(_ op: String) -> Int {
        switch op {
        case "+", "-": return 1
        case "*", "/": return 2
        case "^": return 3
        default: return 0
        }
    }

    private static func shuntingYard(_ tokens: [Token]) -> [Token]? {
        var output: [Token] = []
        var stack: [Token] = []

        for token in tokens {
            switch token {
            case .number, .variable:
                output.append(token)
            case .funcName:
                stack.append(token)
            case .op(let o1):
                while let top = stack.last {
                    if case .op(let o2) = top,
                       (precedence(o2) > precedence(o1) || (precedence(o2) == precedence(o1) && o1 != "^")) {
                        output.append(stack.removeLast())
                    } else if case .funcName = top {
                        output.append(stack.removeLast())
                    } else {
                        break
                    }
                }
                stack.append(token)
            case .leftParen:
                stack.append(token)
            case .rightParen:
                var foundLeft = false
                while let top = stack.popLast() {
                    if case .leftParen = top {
                        foundLeft = true
                        break
                    } else {
                        output.append(top)
                    }
                }
                if !foundLeft { return nil }
                if let top = stack.last, case .funcName = top {
                    output.append(stack.removeLast())
                }
            }
        }

        while let top = stack.popLast() {
            if case .leftParen = top { return nil }
            output.append(top)
        }
        return output
    }

    private static func evalRPN(_ rpn: [Token], x: Double) -> Double? {
        var stack: [Double] = []
        for token in rpn {
            switch token {
            case .number(let v):
                stack.append(v)
            case .variable:
                stack.append(x)
            case .op(let o):
                guard stack.count >= 2 else { return nil }
                let b = stack.removeLast()
                let a = stack.removeLast()
                switch o {
                case "+": stack.append(a + b)
                case "-": stack.append(a - b)
                case "*": stack.append(a * b)
                case "/":
                    if b == 0 { return nil }
                    stack.append(a / b)
                case "^": stack.append(pow(a, b))
                default: return nil
                }
            case .funcName(let fn):
                guard let a = stack.popLast() else { return nil }
                switch fn {
                case "sin": stack.append(sin(a))
                case "cos": stack.append(cos(a))
                case "tan": stack.append(tan(a))
                case "asin": stack.append(asin(a))
                case "acos": stack.append(acos(a))
                case "atan": stack.append(atan(a))
                case "sqrt": stack.append(sqrt(a))
                case "abs": stack.append(abs(a))
                case "ln": stack.append(log(a))
                case "log": stack.append(log10(a))
                case "exp": stack.append(exp(a))
                case "floor": stack.append(floor(a))
                case "ceil": stack.append(ceil(a))
                default: return nil
                }
            default:
                return nil
            }
        }
        guard stack.count == 1, let res = stack.first, res.isFinite else { return nil }
        return res
    }
}

// MARK: - 函數資料模型
struct FunctionItem: Identifiable {
    let id = UUID()
    var expression: String
    var color: Color
    var isVisible: Bool = true
}

// MARK: - 主介面
struct ContentView: View {
    @State private var functions: [FunctionItem] = [
        FunctionItem(expression: "sin(x) * x", color: .blue),
        FunctionItem(expression: "0.2x^2 - 3", color: .red)
    ]
    @State private var newExpression: String = ""
    @State private var scale: CGFloat = 45.0        // 每單位多少像素
    @State private var lastScale: CGFloat = 45.0
    @State private var offset: CGSize = .zero       // 畫布中心偏移量
    @State private var lastOffset: CGSize = .zero
    @State private var traceX: Double? = nil        // 追蹤點 X 座標
    @State private var showSheet: Bool = true

    private let palette: [Color] = [.blue, .red, .green, .orange, .purple, .pink, .teal]

    var body: some View {
        NavigationStack {
            VStack(spacing: 0) {
                // 畫布區域
                GeometryReader { geo in
                    ZStack {
                        Color(uiColor: .systemBackground)

                        Canvas { context, size in
                            drawGridAndAxes(context: context, size: size)
                            drawFunctions(context: context, size: size)
                            drawTracePoint(context: context, size: size)
                        }
                        .gesture(
                            DragGesture(minimumDistance: 0)
                                .onChanged { value in
                                    if value.translation.width == 0 && value.translation.height == 0 {
                                        updateTrace(at: value.location, in: geo.size)
                                    } else {
                                        offset = CGSize(
                                            width: lastOffset.width + value.translation.width,
                                            height: lastOffset.height + value.translation.height
                                        )
                                        traceX = nil
                                    }
                                }
                                .onEnded { value in
                                    if abs(value.translation.width) < 3 && abs(value.translation.height) < 3 {
                                        updateTrace(at: value.location, in: geo.size)
                                    } else {
                                        lastOffset = offset
                                    }
                                }
                        )
                        .gesture(
                            MagnificationGesture()
                                .onChanged { val in
                                    let nextScale = lastScale * val
                                    scale = min(max(nextScale, 8.0), 400.0)
                                }
                                .onEnded { _ in
                                    lastScale = scale
                                }
                        )

                        // 追蹤數值浮動提示
                        if let tx = traceX {
                            VStack(alignment: .leading, spacing: 4) {
                                Text(String(format: "x = %.4f", tx))
                                    .font(.caption.monospaced().bold())
                                ForEach(functions.filter { $0.isVisible }) { fn in
                                    if let y = MathEvaluator.evaluate(fn.expression, x: tx) {
                                        HStack(spacing: 6) {
                                            Circle()
                                                .fill(fn.color)
                                                .frame(width: 8, height: 8)
                                            Text(String(format: "y = %.4f", y))
                                                .font(.caption.monospaced())
                                        }
                                    }
                                }
                            }
                            .padding(10)
                            .background(.ultraThinMaterial, in: RoundedRectangle(cornerRadius: 10))
                            .frame(maxWidth: .infinity, maxHeight: .infinity, alignment: .topLeading)
                            .padding()
                        }
                    }
                }

                Divider()

                // 底部函數控制列
                VStack(spacing: 10) {
                    // 輸入新函數
                    HStack {
                        Text("f(x) =")
                            .font(.headline.monospaced())
                            .foregroundStyle(.secondary)
                        TextField("例如: cos(x) + x/2", text: $newExpression)
                            .textInputAutocapitalization(.never)
                            .autocorrectionDisabled()
                            .font(.body.monospaced())
                            .padding(8)
                            .background(Color(uiColor: .secondarySystemBackground), in: RoundedRectangle(cornerRadius: 8))
                            .onSubmit(addFunction)

                        Button(action: addFunction) {
                            Image(systemName: "plus.circle.fill")
                                .font(.title2)
                        }
                        .disabled(newExpression.trimmingCharacters(in: .whitespaces).isEmpty)
                    }

                    // 快捷符號按鈕列
                    ScrollView(.horizontal, showsIndicators: false) {
                        HStack(spacing: 8) {
                            ForEach(["x", "^", "sin(", "cos(", "tan(", "sqrt(", "ln(", "pi", "(", ")"], id: \.self) { symbol in
                                Button(symbol) {
                                    newExpression += symbol
                                }
                                .font(.caption.monospaced().bold())
                                .padding(.horizontal, 10)
                                .padding(.vertical, 6)
                                .background(Color(uiColor: .tertiarySystemFill), in: Capsule())
                            }
                        }
                    }

                    // 已新增函數列表
                    if showSheet {
                        ScrollView {
                            VStack(spacing: 8) {
                                ForEach($functions) { $fn in
                                    HStack {
                                        Button {
                                            fn.isVisible.toggle()
                                        } label: {
                                            Image(systemName: fn.isVisible ? "eye.fill" : "eye.slash")
                                                .foregroundStyle(fn.isVisible ? fn.color : .gray)
                                        }

                                        TextField("表達式", text: $fn.expression)
                                            .textInputAutocapitalization(.never)
                                            .autocorrectionDisabled()
                                            .font(.subheadline.monospaced())

                                        Button(role: .destructive) {
                                            functions.removeAll { $0.id == fn.id }
                                        } label: {
                                            Image(systemName: "trash")
                                                .font(.caption)
                                        }
                                    }
                                    .padding(.horizontal, 10)
                                    .padding(.vertical, 6)
                                    .background(Color(uiColor: .secondarySystemBackground), in: RoundedRectangle(cornerRadius: 8))
                                }
                            }
                        }
                        .frame(maxHeight: 140)
                    }
                }
                .padding()
                .background(Color(uiColor: .systemBackground))
            }
            .navigationTitle("函數畫圖器")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .topBarLeading) {
                    Button {
                        showSheet.toggle()
                    } label: {
                        Image(systemName: showSheet ? "chevron.down" : "list.bullet")
                    }
                }
                ToolbarItem(placement: .topBarTrailing) {
                    Button("重置視角") {
                        withAnimation(.spring()) {
                            scale = 45.0
                            lastScale = 45.0
                            offset = .zero
                            lastOffset = .zero
                            traceX = nil
                        }
                    }
                }
            }
        }
    }

    private func addFunction() {
        let trimmed = newExpression.trimmingCharacters(in: .whitespaces)
        guard !trimmed.isEmpty else { return }
        let color = palette[functions.count % palette.count]
        functions.append(FunctionItem(expression: trimmed, color: color))
        newExpression = ""
    }

    private func updateTrace(at point: CGPoint, in size: CGSize) {
        let originX = size.width / 2 + offset.width
        traceX = Double((point.x - originX) / scale)
    }

    // 動態計算合適的格線間距
    private func niceStep() -> Double {
        let rawStep = 60.0 / Double(scale)
        let mag = pow(10.0, floor(log10(rawStep)))
        let norm = rawStep / mag
        if norm < 1.5 { return 1.0 * mag }
        if norm < 3.5 { return 2.0 * mag }
        if norm < 7.5 { return 5.0 * mag }
        return 10.0 * mag
    }

    private func drawGridAndAxes(context: GraphicsContext, size: CGSize) {
        let originX = size.width / 2 + offset.width
        let originY = size.height / 2 + offset.height
        let step = niceStep()
        let pixelStep = CGFloat(step) * scale

        let minXIndex = Int(floor(-originX / pixelStep))
        let maxXIndex = Int(ceil((size.width - originX) / pixelStep))
        let minYIndex = Int(floor((originY - size.height) / pixelStep))
        let maxYIndex = Int(ceil(originY / pixelStep))

        // 垂直格線與 X 軸刻度
        for i in minXIndex...maxXIndex {
            let xPos = originX + CGFloat(i) * pixelStep
            var path = Path()
            path.move(to: CGPoint(x: xPos, y: 0))
            path.addLine(to: CGPoint(x: xPos, y: size.height))
            context.stroke(path, with: .color(.gray.opacity(i == 0 ? 0.7 : 0.2)), lineWidth: i == 0 ? 1.5 : 0.7)

            if i != 0 {
                let val = Double(i) * step
                let label = formatAxisNumber(val)
                let text = Text(label).font(.system(size: 10, design: .monospaced)).foregroundStyle(.secondary)
                let labelY = min(max(originY + 10, 12), size.height - 12)
                context.draw(text, at: CGPoint(x: xPos, y: labelY))
            }
        }

        // 水平格線與 Y 軸刻度
        for j in minYIndex...maxYIndex {
            let yPos = originY - CGFloat(j) * pixelStep
            var path = Path()
            path.move(to: CGPoint(x: 0, y: yPos))
            path.addLine(to: CGPoint(x: size.width, y: yPos))
            context.stroke(path, with: .color(.gray.opacity(j == 0 ? 0.7 : 0.2)), lineWidth: j == 0 ? 1.5 : 0.7)

            if j != 0 {
                let val = Double(j) * step
                let label = formatAxisNumber(val)
                let text = Text(label).font(.system(size: 10, design: .monospaced)).foregroundStyle(.secondary)
                let labelX = min(max(originX - 18, 22), size.width - 22)
                context.draw(text, at: CGPoint(x: labelX, y: yPos))
            }
        }
    }

    private func formatAxisNumber(_ val: Double) -> String {
        if abs(val - round(val)) < 1e-6 {
            return String(format: "%.0f", val)
        } else if abs(val * 10 - round(val * 10)) < 1e-5 {
            return String(format: "%.1f", val)
        } else {
            return String(format: "%.2g", val)
        }
    }

    private func drawFunctions(context: GraphicsContext, size: CGSize) {
        let originX = size.width / 2 + offset.width
        let originY = size.height / 2 + offset.height
        let sampleStep: CGFloat = 1.5 // 每 1.5 像素採樣一次，兼顧平滑度與效能

        for fn in functions where fn.isVisible {
            var path = Path()
            var isDrawing = false
            var lastY: CGFloat? = nil

            var px: CGFloat = 0
            while px <= size.width {
                let xVal = Double((px - originX) / scale)
                if let yVal = MathEvaluator.evaluate(fn.expression, x: xVal) {
                    let py = originY - CGFloat(yVal) * scale

                    // 避免漸近線（如 tan(x) 或 1/x）畫出貫穿螢幕的垂直連線
                    let isDiscontinuous: Bool
                    if let prevY = lastY, abs(py - prevY) > size.height * 1.2 {
                        isDiscontinuous = true
                    } else {
                        isDiscontinuous = false
                    }

                    if !isDrawing || isDiscontinuous {
                        path.move(to: CGPoint(x: px, y: py))
                        isDrawing = true
                    } else {
                        path.addLine(to: CGPoint(x: px, y: py))
                    }
                    lastY = py
                } else {
                    isDrawing = false
                    lastY = nil
                }
                px += sampleStep
            }

            context.stroke(path, with: .color(fn.color), style: StrokeStyle(lineWidth: 2.3, lineCap: .round, lineJoin: .round))
        }
    }

    private func drawTracePoint(context: GraphicsContext, size: CGSize) {
        guard let tx = traceX else { return }
        let originX = size.width / 2 + offset.width
        let originY = size.height / 2 + offset.height
        let px = originX + CGFloat(tx) * scale

        var guide = Path()
        guide.move(to: CGPoint(x: px, y: 0))
        guide.addLine(to: CGPoint(x: px, y: size.height))
        context.stroke(guide, with: .color(.secondary.opacity(0.5)), style: StrokeStyle(lineWidth: 1, dash: [4, 4]))

        for fn in functions where fn.isVisible {
            if let ty = MathEvaluator.evaluate(fn.expression, x: tx) {
                let py = originY - CGFloat(ty) * scale
                let dotRect = CGRect(x: px - 5, y: py - 5, width: 10, height: 10)
                context.fill(Path(ellipseIn: dotRect), with: .color(fn.color))
                context.stroke(Path(ellipseIn: dotRect), with: .color(.white), lineWidth: 1.5)
            }
        }
    }
}
