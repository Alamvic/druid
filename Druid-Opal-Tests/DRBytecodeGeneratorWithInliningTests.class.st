Class {
	#name : 'DRBytecodeGeneratorWithInliningTests',
	#superclass : 'DRMethodCompilerTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> methodWithInlinedBlockCapturingAssertionArguments [
	"TestCase>>assert:equals: creates a description block that captures both of its arguments.
	This is the smallest method that reproduces the missing outer-temporary dependency."

	self assert: 1 equals: 1
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> test001_InlineAndReturnToDoResult [

	| newMethod receiver result |
	newMethod := self compileSelector: #returnToDo fromClass: DROpalExamples.
	
	"The message was inlined"
	self deny: (newMethod messages includes: #to:do:). 
	
	receiver := DROpalExamples new.
	result := newMethod valueWithReceiver: receiver.

	self assert: result equals: 1
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> test002_InlineMethodWithExplicitReturn [

	| newMethod receiver result |
	newMethod := self compileSelector: #messageSendWithExplicitReturn fromClass: DROpalExamples.
	
	"The message was inlined"
	self assert: newMethod messages isEmpty. 
	
	receiver := DROpalExamples new.
	result := newMethod valueWithReceiver: receiver.
	self assert: result equals: 84
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> test003_InlineMethodWithImplicitReturn [

	| newMethod receiver result |
	newMethod := self compileSelector: #messageSendWithImplicitReturn fromClass: DROpalExamples.
	
	"The message was inlined"
	self deny: (newMethod messages includes: #timesRepeat:). 
	
	receiver := DROpalExamples new.
	result := newMethod valueWithReceiver: receiver.

	self assert: result equals: 2
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testInlineConstantReceiverCapturedByClosure [

	                | newMethod receiver result |
	                newMethod := self
		                             compileSelector:
		                             #methodInlineConstantReceiverCapturedByClosure
		                             fromClass: DROpalExamples.
	                receiver := DROpalExamples new.
	                result := newMethod valueWithReceiver: receiver.
	                self assert: result equals: 'test'
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testInlineConstantReceiverUsedInBasicAt [

	                | newMethod receiver result |
	                newMethod := self
		                             compileSelector:
		                             #methodInlineConstantReceiverUsedInBasicAt
		                             fromClass: DROpalExamples.
	                receiver := DROpalExamples new.
	                result := newMethod valueWithReceiver: receiver.
	                self assert: result equals: 9
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testInlineConstantReceiverUsedInMessageSend [

	                | newMethod receiver result |
	                newMethod := self
		                             compileSelector:
		                             #methodInlineConstantReceiverUsedInMessageSend
		                             fromClass: DROpalExamples.
	                receiver := DROpalExamples new.
	                result := newMethod valueWithReceiver: receiver.
	                self assert: result
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInline [

	self assertCompilationFor: #basicInlineMethod fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineAvoidSuperCalls [

	self assertCompilationFor: #inlineMethodWithSuper fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineBlockTwoOuterScopes [

	self assertCompilationFor: #methodBlockTwoOuterScopes fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineBlockWithValueCalledTwice [

	self
		assertCompilationFor: #methodBlockWithValueCalledTwice
		fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineCollisionVariable [

	self assertCompilationFor: #collisionInlineMethod fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineFailsWithUnresolvedNonLocalReturns [

	| inline |
	inline := compilerCompiler optimisations removeFirst.
	self assert: inline class equals: DRInline.

	self
		should: [
				self
					assertCompilationFor: #methodInlineUnresolvedBlockNonLocalReturn
					fromClass: DROpalExamples ]
		raise: Error
		withExceptionDo: [ :err |
			self assert: (err messageText beginsWith: 'Non-local return') ]
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineLoop [

	self assertCompilationFor: #methodWithoutInnerDependencies fromClass: DROpalExamples 
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineObjectAccessInstVar [

	self assertCompilationFor: #basicInlineMethodAccesInstVar fromClass: DROpalExamples checkByteCode: 'send: #instVarAt:'
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineObjectSettingInstVar [

	self assertCompilationFor: #basicInlineMethodSettingInstVar fromClass: DROpalExamples checkByteCode: 'send: #instVarAt:put:'
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineSelfAccessInstVar [

	self assertCompilationFor: #basicInlineMethodSelfAccesInstVar fromClass: DROpalExamples checkByteCode: 'pushInstVar:'
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineSelfSettingInstVar [

	self assertCompilationFor: #basicInlineMethodSelfSettingInstVar fromClass: DROpalExamples checkByteCode: 'storeInstVar:'.
	self assertCompilationFor: #basicInlineMethodSelfSettingInstVarOnReturn fromClass: DROpalExamples checkByteCode: 'storeInstVar:'.
	self assertCompilationFor: #basicInlineMethodSelfSettingInstVarWithUsers fromClass: DROpalExamples checkByteCode: 'storeInstVar:'.
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineToDo [

	self assertCompilationFor: #methodWithToDo fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlineToDoInner [

	self assertCompilationFor: #methodWithTwoToDos fromClass: DROpalExamples
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlinedWhileTrue [

	self assertCompilationFor: #simpleMethodWithBlockWhileTrue fromClass: DROpalExamples 
]

{ #category : 'vrac' }
DRBytecodeGeneratorWithInliningTests >> testMethodInlinedWhileTrueWithTemp [

	self assertCompilationFor: #simpleMethodWithBlockWhileTrueWithTemp fromClass: DROpalExamples 
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithInlinedBlockCapturingArgument [

	| newMethod |
	compilerCompiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector: #methodWithInlinedBlockCapturingArgument:
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithInlinedBlockCapturingArgument:
		arguments: { 42 }.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithInlinedBlockCapturingArgument:
		arguments: { 0 }
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithInlinedBlockCapturingAssertionArguments [

	| newMethod |
	compilerCompiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector: #methodWithInlinedBlockCapturingAssertionArguments
		             fromClass: self class
						 doing: [:cfg | "Second optimization for more inlines"
							compilerCompiler optimize: cfg].
	self
		assert: newMethod
		equalsResult: self class >> #methodWithInlinedBlockCapturingAssertionArguments

]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithInlinedBlockCapturingOuterTemp [

	| newMethod |
	compilerCompiler irGenerator typeSystem:
		DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector:
		             #methodWithInlinedBlockCapturingOuterTemp
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult:
		DROpalExamples >> #methodWithInlinedBlockCapturingOuterTemp
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithInlinedBlockCapturingTwoOuterVariables [

	| newMethod |
	compilerCompiler irGenerator typeSystem:
		DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector:
		             #methodBlockTwoOuterScopesWithInlinedArgument
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult:
		DROpalExamples >> #methodBlockTwoOuterScopesWithInlinedArgument
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithInlinedBlockNotCapturingArgument [

	| newMethod |
	compilerCompiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector: #methodWithInlinedBlockNotCapturingArgument:
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithInlinedBlockNotCapturingArgument:
		arguments: { 42 }.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithInlinedBlockNotCapturingArgument:
		arguments: { 0 }
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithLoopAndInlinedBlockCapturingArgument [

	| newMethod |
	compilerCompiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector: #methodWithLoopInlinedBlockCapturingArgument:
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithLoopInlinedBlockCapturingArgument:
		arguments: { #( 1 2 ) }.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithLoopInlinedBlockCapturingArgument:
		arguments: { #( 2 ) }
]

{ #category : 'tests' }
DRBytecodeGeneratorWithInliningTests >> testMethodWithLoopAndInlinedBlockNotCapturingArgument [

	| newMethod |
	compilerCompiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	newMethod := self
		             compileSelector: #methodWithLoopInlinedBlockNotCapturingArgument:
		             fromClass: DROpalExamples.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithLoopInlinedBlockNotCapturingArgument:
		arguments: { #( 1 2 ) }.
	self
		assert: newMethod
		equalsResult: DROpalExamples >> #methodWithLoopInlinedBlockNotCapturingArgument:
		arguments: { #( 2 ) }
]
