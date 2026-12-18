Class {
	#name : 'DRMethodCompilerTest',
	#superclass : 'TestCase',
	#instVars : [
		'compilerCompiler',
		'bytecodeGenerator',
		'typeSystem',
		'counter'
	],
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'assertion' }
DRMethodCompilerTest >> assert: compiledMethod equalsResult: method [

	self assert: compiledMethod equalsResult: method arguments: {  }
]

{ #category : 'asserting' }
DRMethodCompilerTest >> assert: compiledMethod equalsResult: method arguments: arguments [

	| result expectedResult receiver |
	receiver := compiledMethod methodClass new.

	receiver initialize.
	result := compiledMethod valueWithReceiver: receiver arguments: arguments.

	receiver initialize.
	expectedResult := method valueWithReceiver: receiver arguments: arguments.

	expectedResult isClosure ifTrue: [
		^ self assertClosure: result equals: expectedResult ].

	(expectedResult isCollection and: [
		 expectedResult isNotEmpty and: [ expectedResult anyOne isClosure ] ])
		ifTrue: [
			self assert: result size equals: expectedResult size.
			expectedResult doWithIndex: [ :elem :i |
				self assertClosure: (result at: i) equals: elem ].
			^ self ].

	self assert: result equals: expectedResult
]

{ #category : 'asserting' }
DRMethodCompilerTest >> assertClosure: result equals: expected [

	| blockResult blockExpected |

	self assert: result isClosure.
	self assert: expected isClosure.	
	self assert: result argumentCount equals: expected argumentCount.
	
	"Try some value?"
	blockResult := result valueWithArguments: (Array ofSize: result argumentCount).
	blockExpected := result valueWithArguments: (Array ofSize: result argumentCount).
	self assert: blockResult equals: blockExpected
]

{ #category : 'assertion' }
DRMethodCompilerTest >> assertCompilationFor: aSelector fromClass: aClass [

	| compiledMethod expectedMethod |
	expectedMethod := aClass >> aSelector.
	compiledMethod := self compileSelector: aSelector fromClass: aClass.

	self assert: compiledMethod equalsResult: expectedMethod
]

{ #category : 'assertion' }
DRMethodCompilerTest >> assertCompilationFor: aSelector fromClass: aClass checkByteCode: byteCode [

	| compiledMethod expectedMethod |
	self setUp.
		
	expectedMethod := aClass >> aSelector.
	compiledMethod := self compileSelector: aSelector fromClass: aClass.
	
	self assert: (self checkByteCode: byteCode in: compiledMethod ir).
	self assert: compiledMethod equalsResult: expectedMethod
]

{ #category : 'assertion' }
DRMethodCompilerTest >> assertCompilationNoInlineFor: aSelector fromClass: aClass arguments: args [

	| compiledMethod expectedMethod |
	compilerCompiler configureForCompilerClassWithoutInline: nil.

	expectedMethod := aClass >> aSelector.

	compiledMethod := self compileSelector: aSelector fromClass: aClass.

	self
		assert: compiledMethod
		equalsResult: expectedMethod
		arguments: args
]

{ #category : 'assertion' }
DRMethodCompilerTest >> checkByteCode: byteCode in: compiledMethodIR [
	"check if the provided bytecode exist in the compiledMethod IR"
	
	^ compiledMethodIR startSequence sequence anySatisfy: [ :each | each printString includesAll: byteCode]
]

{ #category : 'tests' }
DRMethodCompilerTest >> compileSelector: selector fromClass: aClass [

	^ self compileSelector: selector fromClass: aClass doing: [  ]
]

{ #category : 'tests' }
DRMethodCompilerTest >> compileSelector: selector fromClass: aClass doing: aBlock [

	| method cfg |
	method := aClass >> selector.	
	cfg := self generateDruidIRFor: method.
	aBlock cull: cfg.
	method := self generateMethodFromCFG: cfg withSelector: selector.
	method methodClass: aClass.
	^ method
]

{ #category : 'tests' }
DRMethodCompilerTest >> generateDruidIRFor: method [

	| cfg |
	cfg := compilerCompiler generateDruidIRFor: method.
	compilerCompiler optimize: cfg.
	^ cfg
]

{ #category : 'tests' }
DRMethodCompilerTest >> generateDruidIRForSelector: selector [

	^ self generateDruidIRFor: (DROpalExamples lookupSelector: selector)
]

{ #category : 'helpers' }
DRMethodCompilerTest >> generateMethodForSelector: aSelector [

	| cfg method |
	cfg := self generateDruidIRForSelector: aSelector.
	method := self generateMethodFromCFG: cfg withSelector: aSelector.
	^ method
]

{ #category : 'utilities' }
DRMethodCompilerTest >> generateMethodFromCFG: aDRControlFlowGraph withSelector: selector [

	^ DROpalCompiler 
		  generateMethodFromCFG: aDRControlFlowGraph
		  withSelector: selector
		  numArgs: compilerCompiler irGenerator numberOfArguments
]

{ #category : 'tests' }
DRMethodCompilerTest >> incrementCounter [

	counter := counter + 1
]

{ #category : 'running' }
DRMethodCompilerTest >> setUp [
	super setUp.
	
	compilerCompiler := DRMethodCompilerCompiler new.
	compilerCompiler configureForCompilerClass: nil.
	
	bytecodeGenerator := DRTreegraphBytecodeGenerator new.
	
	counter := 0
]

{ #category : 'running' }
DRMethodCompilerTest >> tearDown [

	| aPackage |
	aPackage := PackageOrganizer default packageNamed: 'DrOpal-Extensions' ifAbsent: nil.
	aPackage ifNotNil: [ aPackage removeFromSystem ].
	
	super tearDown.
]
