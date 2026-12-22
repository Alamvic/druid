"
I test DRCollapseTempVectors: applying it to the IR of DROpalExamples methods, I assert how each scope variable is allocated afterwards - plain temp, copied to blocks, or TempVector - including for inlined scopes.
"
Class {
	#name : 'DRCollapseTempVectorsTest',
	#superclass : 'DRMethodOptimizationTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'transforming' }
DRCollapseTempVectorsTest >> inline: aDRMessageSend [

	DRInline new inline: aDRMessageSend
]

{ #category : 'running' }
DRCollapseTempVectorsTest >> setUp [

	super setUp.
	compilerCompiler irGenerator typeSystem:
		DRCustomisationTypeSystem new
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testArgumentNotCapturedStaysArgument [

	| cfg |
	cfg := self generateDruidIRFor: #simpleMethodWith1Arg:.
	cfg applyOptimisation: DRCollapseTempVectors.

	self
		assert: cfg scope argumentNames equals: #( argument );
		assert: cfg scope outerCopiedVarNames isEmpty;
		assert: cfg scope tempVectorVarNames isEmpty;
		deny: (cfg scope isCopiedVariable: #argument);
		deny: (cfg scope isVectorVariable: #argument)
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testConditionalStoreAfterBlockIsVector [

	| cfg |
	cfg := self generateDruidIRFor:
		       #methodBlockTempConditionalWritingAfter.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: (cfg scope isVectorVariable: #t)
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testInlineMethodBlock [

	| cfg blockCFG inlinedBlockScope inlinedMethodScope send vector1 |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadAndWrite.
	send := cfg messageSends first.
	self inline: send.
	cfg applyOptimisation: (DRCleanScopes then: DRDeadCodeElimination). "Clean a bit for quering"
	cfg applyOptimisation: DRCollapseTempVectors.

	blockCFG := cfg allBlockClosures last blockCFG.

	"Scopes: Block -> Inlined (block) -> Inlined (method) -> Send (empty) -> Method"
	inlinedBlockScope := blockCFG scope outerScope.
	inlinedMethodScope := inlinedBlockScope outerScope.
	self assert: inlinedMethodScope outerScope equals: send inlinedScope.
	self assert: send inlinedScope outerScope equals: cfg scope.

	self assert: cfg scope inlinedScopes unique equals: send inlinedScope.
	self
		assert: send inlinedScope inlinedScopes unique
		equals: inlinedMethodScope.
	self
		assert: inlinedMethodScope inlinedScopes unique
		equals: inlinedBlockScope.

	"Temp vectors"
	vector1 := { ('0vector0' -> #( #temp2 #temp1 )) } asOrderedDictionary.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope outerCopiedVarNames isEmpty.

	self assert: send inlinedScope isEmpty.

	self assert: inlinedMethodScope argumentNames isEmpty.
	self assert: inlinedMethodScope tempVarNames equals: #( tmp1 ).
	self assert: inlinedMethodScope definedTempVectors isEmpty.

	self assert: inlinedBlockScope argumentNames isEmpty.
	self assert: inlinedBlockScope definedTempVectors isEmpty.
	self assert: inlinedBlockScope outerCopiedVarNames equals: #( x ).
	self
		assert: inlinedBlockScope allIncomingCopiedVarNames
		equals: #( '0vector0' ).

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope definedTempVectors isEmpty.
	self assert: blockCFG scope outerCopiedVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( '0vector0' x )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testInlineMethodBlockTwoOuterScopes [

	| cfg blockCFG inlinedScope valueMessage blockScope blockReturn send |
	cfg := self generateDruidIRFor: #methodBlockTwoOuterScopes.
	send := cfg messageSends first.
	self inline: send.
	cfg applyOptimisation: DRCollapseTempVectors.

	blockCFG := cfg allBlockClosures unique blockCFG.

	"Scopes 1: Block -> Inlined -> Send (empty) -> Method"
	blockScope := blockCFG scope.
	inlinedScope := blockScope outerScope.
	self assert: inlinedScope outerScope equals: send inlinedScope.
	self assert: send inlinedScope outerScope equals: cfg scope.
	self assert: cfg scope inlinedScopes first equals: send inlinedScope.

	"Scopes 2: Non-inlined (nil) -> Method"
	valueMessage := cfg messageSends unique.
	self assert: valueMessage inlinedScope isNil.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames equals: #( temp block ).
	self assert: cfg scope definedTempVectors isEmpty.
	self assert: cfg scope outerCopiedVarNames isEmpty.

	self assert: send inlinedScope isEmpty.

	self assert: inlinedScope argumentNames isEmpty.
	self assert: inlinedScope definedTempVectors isEmpty.
	self assert: inlinedScope outerCopiedVarNames equals: #( arg ).

	blockReturn := blockCFG lastBasicBlock endInstruction.
	self assert: blockReturn isReturn.
	self assert: blockReturn returnedValue isLoadArgument.
	self assert: blockReturn returnedValue scope equals: inlinedScope
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testInlineMethodCollisionTemporaries [

	| cfg inlinedMethodScope1 inlinedBlockScope1 inlinedStore1 inlinedStore2 inlinedMethodScope2 inlinedBlockScope2 send1 send2 sendScope1 sendScope2 vector1 |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadAndWrite.
	send1 := cfg messageSends first.
	self inline: send1.
	send2 := cfg messageSends first.
	self inline: send2.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: cfg messageSends isEmpty.

	"Scopes: Inlined (block) -> Inlined (method) -> Send (empty) -> Inlined (block) -> Inlined (method) -> Send (empty) -> Method"
	sendScope1 := cfg scope inlinedScopes unique.
	self assert: sendScope1 equals: send1 inlinedScope.
	inlinedMethodScope1 := sendScope1 inlinedScopes unique.
	self assert: inlinedMethodScope1 node isMethod.
	inlinedBlockScope1 := inlinedMethodScope1 inlinedScopes unique.
	self assert: inlinedBlockScope1 node isBlock.
	sendScope2 := inlinedBlockScope1 inlinedScopes unique.
	self assert: sendScope2 equals: send2 inlinedScope.
	inlinedMethodScope2 := sendScope2 inlinedScopes unique.
	self assert: inlinedMethodScope2 node isMethod.
	inlinedBlockScope2 := inlinedMethodScope2 inlinedScopes unique.
	self assert: inlinedBlockScope2 node isBlock.

	self assert: sendScope1 outerScope equals: cfg scope.
	self assert: inlinedMethodScope1 outerScope equals: sendScope1.
	self
		assert: inlinedBlockScope1 outerScope
		equals: inlinedMethodScope1.
	self assert: sendScope2 outerScope equals: inlinedBlockScope1.
	self assert: inlinedMethodScope2 outerScope equals: sendScope2.
	self
		assert: inlinedBlockScope2 outerScope
		equals: inlinedMethodScope2.

	"All temps are inlined in different vectors"
	vector1 := { ('0vector0' -> #( #temp2 #temp1 )) } asOrderedDictionary.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope outerCopiedVarNames isEmpty.

	self assert: send1 inlinedScope isEmpty.

	self assert: inlinedMethodScope1 argumentNames isEmpty.
	self
		assert: inlinedMethodScope1 tempVarNames
		equals: #( #tmp1 #aBlock ).
	self assert: inlinedMethodScope1 definedTempVectors isEmpty.
	self assert: inlinedMethodScope1 outerCopiedVarNames isEmpty.

	self assert: inlinedBlockScope1 argumentNames isEmpty.
	self assert: inlinedBlockScope1 tempVarNames isEmpty.
	self assert: inlinedBlockScope1 definedTempVectors isEmpty.
	self assert: inlinedBlockScope1 outerCopiedVarNames equals: #( #x ).
	self
		assert: inlinedBlockScope1 allIncomingCopiedVarNames
		equals: #( '0vector0' ).

	self assert: send2 inlinedScope isEmpty.

	self assert: inlinedMethodScope2 argumentNames isEmpty.
	self
		assert: inlinedMethodScope2 tempVarNames
		equals: #( #tmp1_8 #aBlock_8 ).
	self assert: inlinedMethodScope2 definedTempVectors isEmpty.
	self assert: inlinedMethodScope2 outerCopiedVarNames isEmpty.

	self assert: inlinedBlockScope2 argumentNames isEmpty.
	self assert: inlinedBlockScope2 tempVarNames equals: #( #y ).
	self assert: inlinedBlockScope2 definedTempVectors isEmpty.
	self assert: inlinedBlockScope2 outerCopiedVarNames isEmpty.
	self
		assert: inlinedBlockScope2 allIncomingCopiedVarNames
		equals: #( '0vector0' #x ).

	"Each store instruction points to its own scope with non-colliding names"
	inlinedStore1 := cfg instructions detect: [ :i |
		                 i isStore and: [ i variableName = #tmp1 ] ].
	inlinedStore2 := cfg instructions detect: [ :i |
		                 i isStore and: [ i variableName = #tmp1_8 ] ].
	self assert: inlinedStore1 scope equals: inlinedMethodScope1.
	self assert: inlinedStore2 scope equals: inlinedMethodScope2
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testInlineMultiMethods [

	| cfg block1CFG block2CFG inlinedMethod1Scope send inlinedMethod2Scope vector1 |
	compilerCompiler irGenerator typeSystem: DRPragmaBasedTypeSystem new.
	cfg := self generateDruidIRFor: #methodWithMultipleTypeAnnotations:.
	send := cfg messageSends first.
	self inline: send.
	cfg applyOptimisation:
		(DRCleanScopes then: DRDeadCodeElimination then: DRPhiSimplication). "Clean a bit for quering"
	cfg applyOptimisation: DRCollapseTempVectors.

	block1CFG := cfg allBlockClosures second blockCFG.
	block2CFG := cfg allBlockClosures last blockCFG.

	"Scopes1: Block1 -> Inlined1 (method) -> Send (empty) -> Method"
	inlinedMethod1Scope := block1CFG scope outerScope.
	self assert: inlinedMethod1Scope node isMethod.
	self assert: inlinedMethod1Scope outerScope equals: send inlinedScope.
	self
		assert: send inlinedScope inlinedScopes first
		equals: inlinedMethod1Scope.

	"Scopes2: Block2 -> Inlined2 (method) -> Send (empty) -> Method"
	inlinedMethod2Scope := block2CFG scope outerScope.
	self assert: inlinedMethod2Scope node isMethod.
	self assert: inlinedMethod2Scope outerScope equals: send inlinedScope.
	self
		assert: send inlinedScope inlinedScopes second
		equals: inlinedMethod2Scope.

	self assert: send inlinedScope outerScope equals: cfg scope.

	"Variables"

	self assert: cfg scope argumentNames equals: #( #aCollection ).
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope definedTempVectors isEmpty.

	self assert: send inlinedScope isEmpty.

	"Inline 1"
	vector1 := { ('2vector3' -> #( #element )) } asOrderedDictionary.
	self assert: inlinedMethod1Scope argumentNames isEmpty.
	self assert: inlinedMethod1Scope tempVarNames isEmpty.
	self assert: inlinedMethod1Scope definedTempVectors equals: vector1.
	self
		assert: inlinedMethod1Scope outerCopiedVarNames
		equals: #( #selectBlock #newCollection #self ).

	self assert: block1CFG scope argumentNames equals: #( index ).
	self assert: block1CFG scope tempVarNames isEmpty.
	self assert: block1CFG scope definedTempVectors isEmpty.
	self assert: block1CFG scope outerCopiedVarNames isEmpty.
	self
		assert: block1CFG scope allIncomingCopiedVarNames
		equals: #( #selectBlock #newCollection  #self '2vector3' ).

	"Inline 2"
	self assert: inlinedMethod2Scope argumentNames isEmpty.
	self assert: inlinedMethod2Scope tempVarNames isEmpty.
	self assert: inlinedMethod2Scope definedTempVectors isEmpty.
	self
		assert: inlinedMethod2Scope outerCopiedVarNames
		equals: #( #aBlock #newCollection_5 ).

	self assert: block2CFG scope argumentNames equals: #( #each ).
	self assert: block2CFG scope tempVarNames isEmpty.
	self assert: block2CFG scope definedTempVectors isEmpty.
	self assert: block2CFG scope outerCopiedVarNames isEmpty.
	self
		assert: block2CFG scope allIncomingCopiedVarNames
		equals: #( #aBlock #newCollection_5 )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodOneArgsWithBlockOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor:
		       #simpleMethodWithBlockReadingArgVariable:.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope argumentNames equals: #( arg ).
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( arg ).

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( arg )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithBlockNoArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor: #simpleMethodWithBlock.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames equals: #( tmp ).
	self assert: cfg scope tempVectorVarNames isEmpty.

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithBlockOneArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor: #simpleMethodWithBlockWithArg.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope isEmpty.

	self assert: blockCFG scope argumentNames equals: #( arg ).
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithNestedBlocksOneLocals [

	| cfg blockCFG innerBlockCFG |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadingOuterTemp.
	blockCFG := cfg messageSends first arguments first blockCFG.
	innerBlockCFG := blockCFG messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.
	self assert: innerBlockCFG scope outerScope equals: blockCFG scope.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( temp ).

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( temp ).

	self assert: innerBlockCFG scope argumentNames isEmpty.
	self assert: innerBlockCFG scope tempVarNames equals: #( y ).
	self assert: innerBlockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( temp )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterConditionalBlockIsVector [

	| cfg |
	cfg := self generateDruidIRFor: #methodBlockConditionTempWritingAfter.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: (cfg scope isVectorVariable: #t)
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterIsVector [

	| cfg |
	cfg := self generateDruidIRFor: #methodBlockTempWritingAfter.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: (cfg scope isVectorVariable: #t)
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreBeforeIsCopied [

	| cfg |
	cfg := self generateDruidIRFor: #methodBlockTempCopied.
	cfg applyOptimisation: DRCollapseTempVectors.

	self
		assert: (cfg scope isCopiedVariable: #t);
		assert: cfg scope tempVectorVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreInsideIsVector [

	| cfg |
	cfg := self generateDruidIRFor: #methodBlockTempWritingInside.
	cfg applyOptimisation: DRCollapseTempVectors.

	self
		assert: (cfg scope isVectorVariable: #t);
		assert: cfg scope outerCopiedVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testTempWrittenInLoopIsVector [

	| cfg |
	cfg := self generateDruidIRFor:
		       #simpleMethodWithBlockWhileTrueWithTemp.
	cfg applyOptimisation: DRCollapseTempVectors.

	self
		assert: (cfg scope withAllInlinedScopes anySatisfy: [ :scope |
					 scope isVectorVariable: #temp ]);
		deny: (cfg scope withAllInlinedScopes anySatisfy: [ :scope |
					 scope isCopiedVariable: #temp ])
]
