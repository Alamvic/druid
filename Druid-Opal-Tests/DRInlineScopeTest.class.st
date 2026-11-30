Class {
	#name : 'DRInlineScopeTest',
	#superclass : 'DRMethodOptimizationTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'transforming' }
DRInlineScopeTest >> inline: aDRMessageSend [

	optimisation inline: aDRMessageSend
]

{ #category : 'initialization' }
DRInlineScopeTest >> setUp [

	super setUp.
	optimisation := DRInline new.
	compilerCompiler irGenerator typeSystem:
		DRCustomisationTypeSystem new.
	compilerCompiler interpreter: self inputClass new
]

{ #category : 'tests' }
DRInlineScopeTest >> testInlineMethodBlock [

	| cfg blockCFG inlinedBlockScope inlinedMethodScope send vector1 vector2 vector3 vector4 |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadAndWrite.
	send := cfg messageSends first.
	self inline: send.
	cfg applyOptimisation: (DRCleanScopes then: DRDeadCodeElimination). "Clean a bit for quering"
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
	vector1 := { ('0vector0' -> #( #temp1 #temp2 )) } asOrderedDictionary.
	vector2 := { ('3vector4' -> #( #tmp1 )) } asOrderedDictionary.
	vector3 := { ('4vector5' -> #( x )) } asOrderedDictionary.
	vector4 := { ('5vector6' -> #( y )) } asOrderedDictionary.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope copiedVars isEmpty.

	self assert: send inlinedScope isEmpty.

	self assert: inlinedMethodScope argumentNames isEmpty.
	self assert: inlinedMethodScope definedTempVectors equals: vector2.
	self assert: inlinedMethodScope copiedVars equals: vector1.

	self assert: inlinedBlockScope argumentNames isEmpty.
	self assert: inlinedBlockScope definedTempVectors equals: vector3.
	self assert: inlinedBlockScope copiedVars equals: vector1 , vector2.

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope definedTempVectors equals: vector4.
	self
		assert: blockCFG scope copiedVars
		equals: vector1 , vector2 , vector3
]

{ #category : 'tests' }
DRInlineScopeTest >> testInlineMethodBlockTwoOuterScopes [

	| cfg blockCFG inlinedScope valueMessage blockScope blockReturn send vector1 vector2 |
	cfg := self generateDruidIRFor: #methodBlockTwoOuterScopes.
	send := cfg messageSends first.
	self inline: send.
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

	"All temps are inlined in different vectors"
	vector1 := { ('0vector0' -> #( temp block )) } asOrderedDictionary.
	vector2 := { ('1vector2' -> #( #arg )) } asOrderedDictionary.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope copiedVars isEmpty.

	self assert: send inlinedScope isEmpty.

	self assert: inlinedScope argumentNames isEmpty.
	self assert: inlinedScope definedTempVectors equals: vector2.
	self assert: inlinedScope copiedVars equals: vector1.

	"Each instruction point to the correct vector"
	blockReturn := blockCFG lastBasicBlock endInstruction.
	self assert: blockReturn isReturn.
	self assert: blockReturn returnedValue isLoadArgument.
	self assert: blockReturn returnedValue scope equals: inlinedScope
]

{ #category : 'tests' }
DRInlineScopeTest >> testInlineMethodCollisionTemporaries [

	| cfg inlinedMethodScope1 inlinedBlockScope1 inlinedStores inlinedMethodScope2 inlinedBlockScope2 send1 send2 sendScope1 sendScope2 vector1 vector2 vector3 vector4 vector5 |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadAndWrite.
	send1 := cfg messageSends first.
	self inline: send1.
	send2 := cfg messageSends first.
	self inline: send2.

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
	vector1 := { ('0vector0' -> #( #temp1 #temp2 )) } asOrderedDictionary.
	vector2 := { ('3vector4' -> #( #tmp1 #aBlock )) } asOrderedDictionary.
	vector3 := { ('4vector5' -> #( x )) } asOrderedDictionary.
	vector4 := { ('7vector8' -> #( #tmp1 #aBlock )) } asOrderedDictionary.
	vector5 := { ('8vector9' -> #( y )) } asOrderedDictionary.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope copiedVars isEmpty.

	self assert: send1 inlinedScope isEmpty.

	self assert: inlinedMethodScope1 argumentNames isEmpty.
	self assert: inlinedMethodScope1 definedTempVectors equals: vector2.
	self assert: inlinedMethodScope1 copiedVars equals: vector1.

	self assert: inlinedBlockScope1 argumentNames isEmpty.
	self assert: inlinedBlockScope1 definedTempVectors equals: vector3.
	self assert: inlinedBlockScope1 copiedVars equals: vector1 , vector2.

	self assert: send2 inlinedScope isEmpty.

	self assert: inlinedMethodScope2 argumentNames isEmpty.
	self assert: inlinedMethodScope2 definedTempVectors equals: vector4.
	self
		assert: inlinedMethodScope2 copiedVars
		equals: vector1 , vector2 , vector3.

	self assert: inlinedBlockScope2 argumentNames isEmpty.
	self assert: inlinedBlockScope2 definedTempVectors equals: vector5.
	self
		assert: inlinedBlockScope2 copiedVars
		equals: vector1 , vector2 , vector3 , vector4.

	"Each instruction point to the correct vector"
	inlinedStores := cfg instructions select: [ :i |
		                 i isStore and: [ i variableName = #tmp1 ] ].
	inlinedStores sort: [ :i1 :i2 | i1 isDominatedBy: i2 ].
	self assert: inlinedStores size equals: 2.
	self assert: inlinedStores first scope equals: inlinedMethodScope1.
	self assert: inlinedStores second scope equals: inlinedMethodScope2
]

{ #category : 'tests' }
DRInlineScopeTest >> testInlineMultiMethods [

	| cfg block1CFG block2CFG inlinedMethod1Scope send inlinedMethod2Scope vector1 vector2a vector3a vector2b vector3b |
	compilerCompiler irGenerator typeSystem: DRPragmaBasedTypeSystem new.
	cfg := self generateDruidIRFor: #methodWithMultipleTypeAnnotations:.
	send := cfg messageSends first.
	self inline: send.
	cfg applyOptimisation:
		(DRCleanScopes then: DRDeadCodeElimination then: DRPhiSimplication). "Clean a bit for quering"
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
	vector1 := { ('0vector0' -> #( #aCollection )) } asOrderedDictionary.
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope definedTempVectors equals: vector1.
	self assert: cfg scope copiedVars isEmpty.

	self assert: send inlinedScope isEmpty.

	"Inline 1"
	vector2a := { ('2vector3'
	             -> #( #newCollection #element #selectBlock )) }
		            asOrderedDictionary.
	self assert: inlinedMethod1Scope argumentNames isEmpty.
	self assert: inlinedMethod1Scope definedTempVectors equals: vector2a.
	self assert: inlinedMethod1Scope copiedVars equals: vector1.

	vector3a := { ('3vector4' -> #( #index )) } asOrderedDictionary.
	self assert: block1CFG scope argumentNames equals: #( index ).
	self assert: block1CFG scope tempVarNames isEmpty.
	self assert: block1CFG scope definedTempVectors equals: vector3a.
	self assert: block1CFG scope copiedVars equals: vector1 , vector2a.

	"Inline 2"
	vector2b := { ('2vector5' -> #( #newCollection #aBlock )) }
		            asOrderedDictionary.
	self assert: inlinedMethod2Scope argumentNames isEmpty.
	self assert: inlinedMethod2Scope definedTempVectors equals: vector2b.
	self assert: inlinedMethod2Scope copiedVars equals: vector1.

	vector3b := { ('5vector6' -> #( #each )) } asOrderedDictionary.
	self assert: block2CFG scope tempVarNames isEmpty.
	self assert: block2CFG scope definedTempVectors equals: vector3b.
	self assert: block2CFG scope copiedVars equals: vector1 , vector2b
]
