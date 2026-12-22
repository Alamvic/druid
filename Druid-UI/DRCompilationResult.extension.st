Extension { #name : 'DRCompilationResult' }

{ #category : '*Druid-UI' }
DRCompilationResult >> inspectionChart: aBuilder [

	<inspectorPresentationOrder: 0 title: 'Chart'>
	| classes compiled failed chart |
	classes := (self classReports select: [ :r | (r at: #failed) > 0 ])
		sorted: [ :a :b | (a at: #failed) > (b at: #failed) ].
	compiled := classes collect: [ :r | r at: #compiled ].
	failed := classes collect: [ :r | r at: #failed ].

	chart := RSCompositeChart new.
	chart extent: 700 @ 300.
	chart add: (RSBarPlot new
		y: compiled;
		color: Color green muchDarker translucent;
		yourself).
	chart add: (RSBarPlot new
		y: failed;
		color: Color red translucent;
		yourself).
	chart addDecoration: (RSChartTitleDecoration new
		title: (String streamContents: [ :s |
			s
				nextPutAll: 'Druid compilation report: ';
				nextPutAll: self packageName asString;
				nextPutAll: ' (';
				print: self compiledMethods;
				nextPut: $/;
				print: self totalMethods;
				nextPutAll: ' compiled, ';
				print: self failedMethods;
				nextPutAll: ' failed)' ]);
		fontSize: 14).
	chart xlabel: 'Classes with failures'.
	chart ylabel: 'Methods'.
	chart horizontalTick
		fromNames: (classes collect: [ :r | r at: #className ]);
		useDiagonalLabel.
	chart verticalTick integer.
	chart build.
	^ SpRoassal3InspectorPresenter new
		canvas: chart canvas;
		yourself
]

{ #category : '*Druid-UI' }
DRCompilationResult >> inspectionFailures: aBuilder [

	                <inspectorPresentationOrder: 10 title: 'Failures'>
	                ^ aBuilder newTable
		                  items: self methodFailures;
		                  addColumn: (SpStringTableColumn
				                   title: 'Class'
				                   evaluated: [ :e | e at: #className ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Selector'
				                   evaluated: [ :e | e at: #selector ]);
		                  addColumn:
			                  (SpStringTableColumn
				                   title: 'Error'
				                   evaluated: [ :e | e at: #error ]);
		                  yourself
]

{ #category : '*Druid-UI' }
DRCompilationResult >> inspectionReport: aBuilder [

	                <inspectorPresentationOrder: 1 title: 'Report'>
	                ^ aBuilder newTable
		                  items: self classReports;
		                  addColumn: (SpStringTableColumn
				                   title: 'Class'
				                   evaluated: [ :e | e at: #className ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Methods'
				                   evaluated: [ :e | (e at: #total) asString ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Compiled'
				                   evaluated: [ :e | (e at: #compiled) asString ]);
		                  addColumn: (SpStringTableColumn
				                   title: 'Failed'
				                   evaluated: [ :e | (e at: #failed) asString ]);
		                  yourself
]
