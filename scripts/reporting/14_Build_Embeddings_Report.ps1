# Refresh the complete appendix and page references while preserving the edited main report.
# Run from the project root after the figure renderer. Microsoft Word is used for pagination.
$ErrorActionPreference='Stop'
Add-Type -AssemblyName System.IO.Compression
Add-Type -AssemblyName System.Drawing
$root=(Get-Location).Path
$reports=Join-Path $root 'reports';$fig=Join-Path $reports 'figures'
$mainPath=Join-Path $reports 'Embeddings_Report.docx';$appendixPath=Join-Path $reports 'Embeddings_Appendix.docx'
$stage=Join-Path $env:TEMP ('iita_appendix_'+[guid]::NewGuid().ToString('N'));[void][IO.Directory]::CreateDirectory($stage)
$backup=Join-Path $root ('archive/report_updates/'+(Get-Date -Format 'yyyyMMdd_HHmmss'))
[void][IO.Directory]::CreateDirectory($backup)
foreach($p in @($mainPath,$appendixPath)){if(!(Test-Path -LiteralPath $p)){throw "Missing $p"};$s=[IO.File]::Open($p,'Open','Read','ReadWrite');$d=[IO.File]::Create((Join-Path $backup (Split-Path $p -Leaf)));$s.CopyTo($d);$d.Dispose();$s.Dispose()}
function Esc($x){[Security.SecurityElement]::Escape([string]$x)}
function Read-XmlEntry($zip,$name){$r=[IO.StreamReader]::new($zip.GetEntry($name).Open());try{return [xml]$r.ReadToEnd()}finally{$r.Dispose()}}
function Write-Entry($zip,$name,$text){$e=$zip.GetEntry($name);if($e){$e.Delete()};$e=$zip.CreateEntry($name);$w=[IO.StreamWriter]::new($e.Open(),[Text.UTF8Encoding]::new($false));try{$w.Write($text)}finally{$w.Dispose()}}
function Copy-ImageEntry($zip,$name,$path){$e=$zip.GetEntry($name);if($e){$e.Delete()};$e=$zip.CreateEntry($name);$d=$e.Open();$s=[IO.File]::OpenRead($path);try{$s.CopyTo($d)}finally{$s.Dispose();$d.Dispose()}}
$wNS='http://schemas.openxmlformats.org/wordprocessingml/2006/main';$rNS='http://schemas.openxmlformats.org/officeDocument/2006/relationships'
function Ns($doc){$n=[Xml.XmlNamespaceManager]::new($doc.NameTable);$n.AddNamespace('w',$wNS);$n.AddNamespace('a','http://schemas.openxmlformats.org/drawingml/2006/main');return ,$n}
function Text-Of($p,$ns){return (($p.SelectNodes('.//w:t',$ns)|ForEach-Object {$_.InnerText}) -join '')}
function Set-Text($p,$text,$ns){$nodes=@($p.SelectNodes('.//w:t',$ns));if(!$nodes.Count){throw 'Paragraph lacks editable text'};$nodes[0].InnerText=$text;foreach($t in $nodes|Select-Object -Skip 1){$t.InnerText=''}}
function Add-PageFooter($zip,[xml]$doc,[xml]$rels,[string]$label){
 $ns=Ns $doc
 $xml='<w:ftr xmlns:w="'+$wNS+'"><w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:rPr><w:sz w:val="19"/></w:rPr><w:t xml:space="preserve">'+(Esc $label)+'</w:t></w:r><w:fldSimple w:instr="PAGE"><w:r><w:t>1</w:t></w:r></w:fldSimple></w:p></w:ftr>'
 Write-Entry $zip 'word/footerPagination.xml' $xml
 $id='rIdAppendixPagination';$existing=@($rels.DocumentElement.ChildNodes|Where-Object Id -eq $id);foreach($e in $existing){[void]$rels.DocumentElement.RemoveChild($e)}
 $r=$rels.CreateElement('Relationship',$rels.DocumentElement.NamespaceURI);$r.SetAttribute('Id',$id);$r.SetAttribute('Type',$rNS+'/footer');$r.SetAttribute('Target','footerPagination.xml');[void]$rels.DocumentElement.AppendChild($r)
 foreach($section in $doc.SelectNodes('//w:sectPr',$ns)){
  # Preserve existing footer content if the edited report already contains footers.
  if($section.SelectNodes('w:footerReference',$ns).Count -and $label -ne 'Appendix | '){continue}
  foreach($old in @($section.SelectNodes('w:footerReference',$ns))){[void]$section.RemoveChild($old)}
  foreach($type in @('default','first')){$f=$doc.CreateElement('w','footerReference',$wNS);$f.SetAttribute('type',$wNS,$type);$f.SetAttribute('id',$rNS,$id);[void]$section.PrependChild($f)}
 }
 $types=Read-XmlEntry $zip '[Content_Types].xml'
 if(!@($types.DocumentElement.ChildNodes|Where-Object PartName -eq '/word/footerPagination.xml').Count){$e=$types.CreateElement('Override',$types.DocumentElement.NamespaceURI);$e.SetAttribute('PartName','/word/footerPagination.xml');$e.SetAttribute('ContentType','application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml');[void]$types.DocumentElement.AppendChild($e)}
 Write-Entry $zip '[Content_Types].xml' $types.OuterXml
}
$jobs=[Collections.Generic.List[object]]::new()
function Job($id,$png,$short,$caption){$p=Join-Path $fig $png;if(!(Test-Path -LiteralPath $p)){throw "Missing $p"};$jobs.Add([pscustomobject]@{figure=$id;png=$png;short_title=$short;caption=$caption;bookmark=('Fig_'+($id -replace '[()]',''));page=0})}
Job 'A1' '08_Holdout_Setting_Table.png' 'Reserved-test settings at the 30% target' 'Figure A1. Candidate reserved-test allocations at the 30% target, compared using class support and training-data retention. These are allocation diagnostics, not model-accuracy results.'
Job 'A2' '09_Holdout_Separation_Boxplots.png' 'Class representation under training-test gaps' 'Figure A2. Class representation under candidate training-test separations. Boxes summarise class-level distributions; they are not confidence intervals or predictive-accuracy tests.'
Job 'A3(a)' 'Spatial_Allocation.png' 'Overall field allocation' 'Figure A3(a). Actual field locations by Training, Test and Embargo allocation before inward buffering. Related geographic groups were allocated together.'
Job 'A3(b)' 'Training_Test_Separation_Zoom.png' 'Actual 250 m training-test separation' 'Figure A3(b). Local example of the saved training-test allocation using original field polygons. The shaded zone and dashed boundary indicate 250 m from reserved-test field edges. Dotted lines show measured distances. Entire geographic groups were embargoed if any member was within the threshold; fields were not clipped at the exclusion boundary.'
Job 'A4' 'Separation_Schematic.png' 'Training-test separation schematic' 'Figure A4. Conceptual representation of the training-test separation and embargo. The drawing is not to scale; the actual polygon example is shown in Figure A3(b).'
Job 'A5' 'Buffer_Example.png' 'Inward buffering and registered pixel eligibility' 'Figure A5. Actual field example showing fixed registered pixel footprints under 0, 5 and 10 m inward buffers. A pixel qualifies when at least 50% of its footprint overlaps the remaining interior. The example does not represent average loss.'
Job 'A6' 'Budget_Screen.png' 'Preliminary class-budget screen' 'Figure A6. Model-based budget screen using three class budgets in example spatial, temporal and spatio-temporal training pools. Points show mean inner-validation field macro-F1 under fixed settings.'
Job 'A7(a)' '03_CV_Block_Size.png' 'Cross-validation block-size comparison' 'Figure A7(a). Cross-validation block sizes compared using class support and retained data. These are allocation diagnostics rather than accuracy results.'
Job 'A7(b)' '05_CV_Separation.png' 'Cross-validation gap comparison' 'Figure A7(b). Cross-validation gaps compared using class support and training-field loss. The selected design used 10 km blocks, three folds and a 250 m gap.'
Job 'A8' 'CM_Embeddings_random_forest_Spatial_Fields.png' 'Spatial confusion matrix: Random Forest' 'Figure A8. Random Forest field confusion matrix combining held-out embeddings predictions across the three spatial folds. Cells show counts and reference-class row percentages.'
Job 'A9' 'CM_Embeddings_xgboost_Spatial_Fields.png' 'Spatial confusion matrix: XGBoost' 'Figure A9. XGBoost field confusion matrix combining held-out embeddings predictions across the three spatial folds. Cells show counts and reference-class row percentages.'
$transfer=Import-Csv -Encoding UTF8 (Join-Path $reports 'tables/Transfer_Matrix_Index.csv')
if($transfer.Count -ne 36){throw 'Expected all 36 transfer confusion matrices'}
foreach($r in $transfer){Job $r.figure $r.png $r.short_title $r.caption}
Job 'A46' '01_Buffer_Retention_Distributions.png' 'Class-level buffer-retention distributions' 'Figure A46. Distributions of field and pixel retention across 11 classes, pooled over 2023-2025, under 0, 5 and 10 m inward buffers. All 11 pooled classes remain at 10 m, but 2023 soybean loses all 6 fields and 26 pixels. Points represent pooled classes; boxes summarise class-level retention.'
Job 'A47' '02_Buffer_Class_Field_Counts.png' 'Exact field retention by class and buffer' 'Figure A47. Training fields retained by class under each inward buffer, using the minimum 50% footprint-overlap rule.'
Job 'A48' '04_CV_Fold_Count.png' 'Cross-validation fold-count comparison' 'Figure A48. Class support and training-field loss across geographic fold-count candidates, with 10 km blocks and a 250 m gap. Each point represents one outer round.'
Job 'A49' '06_All_CV_Combinations.png' 'Joint cross-validation design comparisons' 'Figure A49. Mean training-field loss across all saved cross-validation block-size, fold-count and gap combinations. No predictive-accuracy optimum is inferred.'
Job 'A50' '07_Holdout_Design_Tradeoffs.png' 'Reserved-test allocation trade-offs' 'Figure A50. Class-support and training-field-retention trade-offs across candidate test shares, block sizes and gap distances. Model accuracy was not used to select these allocations.'
Job 'A51' '10_CV_Separation_Class_Boxplots.png' 'Class support under cross-validation gaps' 'Figure A51. Training and validation field counts per class and outer round under geographic gap settings, using 10 km blocks and three folds. Class-round observations are dependent.'
if($jobs.Count -ne 53){throw 'Expected 53 appendix figure panels'}
$mainSources=@('Study_Area_Map.png','Workflow_Embeddings.png','Allocation_fields.png','Allocation_pixels.png','Training_fields.png','Training_pixels.png','JM_Embedding_Class_Separability.png','Embeddings_Spatial.png','CM_Embeddings_svm_linear_Spatial_Fields.png')
if(@($jobs|Where-Object {$_.png -in $mainSources}).Count){throw 'Main-report figure repeated in appendix'}
$body=[Text.StringBuilder]::new();$images=[Collections.Generic.List[string]]::new();$bookmarkCounter=500
function P($text,$style='Normal'){
 [void]$body.Append('<w:p><w:pPr><w:pStyle w:val="'+$style+'"/><w:spacing w:after="120"/></w:pPr><w:r><w:t xml:space="preserve">'+(Esc $text)+'</w:t></w:r></w:p>')
}
function Page{[void]$body.Append('<w:p><w:pPr><w:spacing w:after="0" w:before="0"/><w:rPr><w:sz w:val="2"/></w:rPr></w:pPr><w:r><w:rPr><w:sz w:val="2"/></w:rPr><w:br w:type="page"/></w:r></w:p>')}
function Marked-P($text,$bookmark,$style='Caption'){
 $script:bookmarkCounter++;$id=$script:bookmarkCounter
 [void]$body.Append('<w:p><w:pPr><w:pStyle w:val="'+$style+'"/><w:keepNext w:val="0"/><w:spacing w:before="50" w:after="80"/></w:pPr><w:bookmarkStart w:id="'+$id+'" w:name="'+$bookmark+'"/><w:r><w:rPr><w:sz w:val="19"/></w:rPr><w:t xml:space="preserve">'+(Esc $text)+'</w:t></w:r><w:bookmarkEnd w:id="'+$id+'"/></w:p>')
}
function Table($rows,$widths){
 [void]$body.Append('<w:tbl><w:tblPr><w:tblW w:w="14500" w:type="dxa"/><w:tblLayout w:type="fixed"/><w:tblBorders><w:top w:val="single" w:sz="5"/><w:bottom w:val="single" w:sz="5"/><w:insideH w:val="single" w:sz="2" w:color="DDDDDD"/></w:tblBorders></w:tblPr><w:tblGrid>')
 foreach($w in $widths){[void]$body.Append('<w:gridCol w:w="'+$w+'"/>')};[void]$body.Append('</w:tblGrid>');$n=0
 foreach($row in $rows){
 [void]$body.Append('<w:tr><w:trPr><w:cantSplit/>'+$(if($n -eq 0){'<w:tblHeader/>'})+'</w:trPr>');$c=0
 foreach($v in $row){[void]$body.Append('<w:tc><w:tcPr><w:tcW w:w="'+$widths[$c]+'" w:type="dxa"/></w:tcPr><w:p><w:pPr><w:spacing w:before="20" w:after="20" w:line="210" w:lineRule="auto"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri"/><w:sz w:val="19"/>'+$(if($n -eq 0){'<w:b/>'})+'</w:rPr><w:t>'+(Esc $v)+'</w:t></w:r></w:p></w:tc>');$c++}
 [void]$body.Append('</w:tr>');$n++
 };[void]$body.Append('</w:tbl>')
}
function Figure($j){
 $path=Join-Path $fig $j.png;$im=[Drawing.Image]::FromFile($path);$ratio=$im.Height/$im.Width;$im.Dispose()
 $w=10.3;$h=$w*$ratio;if($h -gt 5.95){$h=5.95;$w=$h/$ratio}
 $cx=[long]($w*914400);$cy=[long]($h*914400);$id=$images.Count+1;$images.Add($path)
 [void]$body.Append(@"
<w:p><w:pPr><w:jc w:val="center"/><w:keepNext/><w:spacing w:before="0" w:after="0"/></w:pPr><w:r><w:drawing><wp:inline><wp:extent cx="$cx" cy="$cy"/><wp:docPr id="$id" name="$($j.figure)"/><a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic><pic:nvPicPr><pic:cNvPr id="$id" name="$($j.figure)"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="rIdAppendixImage$id"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="$cx" cy="$cy"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>
"@)
 Marked-P $j.caption $j.bookmark
}
P 'Appendix: embeddings analysis and validation' 'Title'
P 'Companion to Embeddings_Report.docx. Figures already presented in the main report are not repeated here. This appendix contains the remaining report figures and all remaining full-class, field-level embeddings confusion matrices. Design diagnostics describe class support and data retention, rather than predictive-accuracy experiments.'
Marked-P 'Table A1. Field macro-F1 for the seven classes common to all reference years. Temporal entries are single target-year assessments; spatio-temporal entries are means and standard deviations across geographic folds. Predictions outside the common classes remain errors.' 'Table_A1'
$rows=[Collections.Generic.List[object]]::new();$rows.Add(@('Evaluation','Training year','Target year','Random Forest','XGBoost','Linear SVM'))
foreach($r in Import-Csv -Encoding UTF8 (Join-Path $reports 'tables/Transfer_Results_shared_seven.csv')){$rows.Add(@($r.evaluation_type,$r.training_year,$r.validation_year,$r.random_forest,$r.xgboost,$r.svm_linear))}
Table $rows @(3000,1700,1700,2700,2700,2700)
Page
P 'Appendix figure index' 'Heading1'
P 'Page numbers refer to this separately paginated appendix.'
$rows=[Collections.Generic.List[object]]::new();$rows.Add(@('Figure','Description','Page'))
foreach($j in $jobs){$rows.Add(@($j.figure,$j.short_title,'00'))}
Table $rows @(1400,11700,1400)
foreach($j in $jobs){Page;Figure $j}
$appendixStage=Join-Path $stage 'Embeddings_Appendix.docx'
[IO.File]::Copy($mainPath,$appendixStage)
$z=[IO.Compression.ZipArchive]::new([IO.File]::Open($appendixStage,'Open','ReadWrite'),[IO.Compression.ZipArchiveMode]::Update)
try{
 foreach($e in @($z.Entries|Where-Object {$_.FullName.StartsWith('word/media/')})){$e.Delete()}
 $rels=Read-XmlEntry $z 'word/_rels/document.xml.rels'
 foreach($e in @($rels.DocumentElement.ChildNodes|Where-Object {$_.Type -match '/(image|footer|header|hyperlink)$'})){[void]$rels.DocumentElement.RemoveChild($e)}
 $styles=Read-XmlEntry $z 'word/styles.xml'
 foreach($spec in @(@('Title',36),@('Heading1',28),@('Caption',19))){
  $found=@($styles.DocumentElement.ChildNodes|Where-Object {$_.GetAttribute('styleId',$wNS) -eq $spec[0]})
  if(!$found.Count){[xml]$x='<w:style xmlns:w="'+$wNS+'" w:type="paragraph" w:styleId="'+$spec[0]+'"><w:name w:val="Appendix '+$spec[0]+'"/><w:basedOn w:val="Normal"/><w:pPr><w:keepNext/></w:pPr><w:rPr><w:b/><w:sz w:val="'+$spec[1]+'"/></w:rPr></w:style>';[void]$styles.DocumentElement.AppendChild($styles.ImportNode($x.DocumentElement,$true))}
 }
 Write-Entry $z 'word/styles.xml' $styles.OuterXml
 $decl='xmlns:w="'+$wNS+'" xmlns:r="'+$rNS+'" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"'
 [xml]$doc='<w:document '+$decl+'><w:body>'+$body.ToString()+'<w:sectPr><w:pgSz w:w="16838" w:h="11906" w:orient="landscape"/><w:pgMar w:top="650" w:right="650" w:bottom="650" w:left="650" w:header="300" w:footer="300"/><w:pgNumType w:start="1"/></w:sectPr></w:body></w:document>'
 for($i=0;$i -lt $images.Count;$i++){$id=$i+1;Copy-ImageEntry $z "word/media/appendix$id.png" $images[$i];$r=$rels.CreateElement('Relationship',$rels.DocumentElement.NamespaceURI);$r.SetAttribute('Id',"rIdAppendixImage$id");$r.SetAttribute('Type',$rNS+'/image');$r.SetAttribute('Target',"media/appendix$id.png");[void]$rels.DocumentElement.AppendChild($r)}
 Add-PageFooter $z $doc $rels 'Appendix | '
 Write-Entry $z 'word/document.xml' $doc.OuterXml;Write-Entry $z 'word/_rels/document.xml.rels' $rels.OuterXml
}finally{$z.Dispose()}
Write-Output 'Built complete appendix: 53 panels, including 38 confusion matrices; no main-report figures repeated.'
$word=$null;$adoc=$null;$mdoc=$null
try{
 Write-Output 'Starting hidden Word instance';
 $word=New-Object -ComObject Word.Application
 $word.Visible=$false;$word.DisplayAlerts=0;$word.ScreenUpdating=$false;$word.AutomationSecurity=3
 Write-Output 'Opening appendix in Word';
 $adoc=$word.Documents.Open($appendixStage,$false,$false,$false); Write-Output 'Appendix opened'
 $adoc.Repaginate();Write-Output 'Appendix repaginated'
 for($pass=0;$pass -lt 2;$pass++){
  Write-Output ('Reading figure pages, pass '+$pass); foreach($j in $jobs){$j.page=[int]$adoc.Bookmarks.Item($j.bookmark).Range.Information(3)};Write-Output 'Read figure pages'
  $word.Options.Pagination=$false;for($i=0;$i -lt $jobs.Count;$i++){$adoc.Tables.Item(2).Cell($i+2,3).Range.Text=[string]$jobs[$i].page};Write-Output 'Updated figure index';$word.Options.Pagination=$true
  $adoc.Fields.Update()|Out-Null;$adoc.Repaginate()
 }
 foreach($j in $jobs){if([int]$adoc.Bookmarks.Item($j.bookmark).Range.Information(3) -ne $j.page){throw "Unstable appendix pagination at $($j.figure)"}}
 $tablePage=[int]$adoc.Bookmarks.Item('Table_A1').Range.Information(3)
 $appendixPages=[int]$adoc.ComputeStatistics(2)
 $adoc.Save();Write-Output 'Appendix saved'
 $adoc.Close(0);[void][Runtime.InteropServices.Marshal]::ReleaseComObject($adoc);$adoc=$null
 $jobs|Export-Csv -LiteralPath (Join-Path $stage 'Appendix_Figure_Index.csv') -NoTypeInformation -Encoding UTF8
 Write-Output "Word verified $appendixPages appendix pages and every figure page."
 $page=@{};foreach($j in $jobs){$page[$j.figure]=$j.page}
 function One($id){return 'p. '+$page[$id]}
 function Span($first,$last){return 'pp. '+$page[$first]+'-'+$page[$last]}
 $mainStage=Join-Path $stage 'Embeddings_Report.docx';[IO.File]::Copy($mainPath,$mainStage)
 $z=[IO.Compression.ZipArchive]::new([IO.File]::Open($mainStage,'Open','ReadWrite'),[IO.Compression.ZipArchiveMode]::Update)
 try{
  $doc=Read-XmlEntry $z 'word/document.xml';$ns=Ns $doc;$rels=Read-XmlEntry $z 'word/_rels/document.xml.rels'
  $originalText=@($doc.SelectNodes('//w:body/w:p',$ns)|ForEach-Object {Text-Of $_ $ns})
  $changes=0
  foreach($p in $doc.SelectNodes('//w:body/w:p',$ns)){
   $t=Text-Of $p $ns;$new=$t
   $new=[regex]::Replace($new,'Appendix Figures A1(?: \(p\. \d+\))? and A2(?: \(p\. \d+\))?',('Appendix Figures A1 ('+(One 'A1')+') and A2 ('+(One 'A2')+')'))
   $new=[regex]::Replace($new,'Appendix Figures A3 and A4 show the actual geographic distribution and a schematic of the separation rule\.',('Appendix Figures A3(a)-A3(b) ('+(Span 'A3(a)' 'A3(b)')+') show the overall allocation and the actual local separation; Figure A4 ('+(One 'A4')+') provides the schematic.'))
   $new=[regex]::Replace($new,'Appendix Figure A5\b(?: \(p\. \d+\))?',('Appendix Figure A5 ('+(One 'A5')+')'))
   $new=[regex]::Replace($new,'Appendix Figure A6\b(?: \(p\. \d+\))?',('Appendix Figure A6 ('+(One 'A6')+')'))
   $new=[regex]::Replace($new,'Appendix Figure A7\b(?!\()(?: \(pp\. \d+-\d+\))?',('Appendix Figure A7(a)-A7(b) ('+(Span 'A7(a)' 'A7(b)')+')'))
   $new=[regex]::Replace($new,'Appendix Figures A8(?: \(p\. \d+\))? and A9(?: \(p\. \d+\))?',('Appendix Figures A8 ('+(One 'A8')+') and A9 ('+(One 'A9')+')'))
   $new=[regex]::Replace($new,'Appendix Figures A10[–-]A15(?: \(pp\. \d+-\d+\))? for temporal transfer and A16[–-]A21(?: \(pp\. \d+-\d+\))? for spatio-temporal transfer',('Appendix Figures A10-A15 ('+(Span 'A10' 'A15')+') for temporal transfer and A16-A21 ('+(Span 'A16' 'A21')+') for spatio-temporal transfer'))
   $new=[regex]::Replace($new,'Appendix Table A1(?: \(p\. \d+\))?',('Appendix Table A1 (p. '+$tablePage+')'))
   $new=[regex]::Replace($new,'Appendix Figures A3\(a\)-A3\(b\) \(pp\. \d+-\d+\)',('Appendix Figures A3(a)-A3(b) ('+(Span 'A3(a)' 'A3(b)')+')'))
   $new=[regex]::Replace($new,'Figure A4 \(p\. \d+\)',('Figure A4 ('+(One 'A4')+')'))
   $new=[regex]::Replace($new,'Appendix Figure A7\(a\)-A7\(b\) \(pp\. \d+-\d+\)',('Appendix Figure A7(a)-A7(b) ('+(Span 'A7(a)' 'A7(b)')+')'))
   if($new -ne $t){Set-Text $p $new $ns;$changes++}
  }
  function Upsert-Reference($anchor,$name,$text){
   $marked=$doc.SelectSingleNode('//w:bookmarkStart[@w:name="'+$name+'"]',$ns)
   if($marked){Set-Text $marked.ParentNode $text $ns;return}
   $p=@($doc.SelectNodes('//w:body/w:p',$ns)|Where-Object {(Text-Of $_ $ns).Contains($anchor)})|Select-Object -First 1
   if(!$p){throw "Cannot locate reference insertion point: $anchor"}
   $script:bookmarkCounter++
   [xml]$x='<w:p xmlns:w="'+$wNS+'"><w:pPr><w:pStyle w:val="Normal"/></w:pPr><w:bookmarkStart w:id="'+$script:bookmarkCounter+'" w:name="'+$name+'"/><w:r><w:t xml:space="preserve">'+(Esc $text)+'</w:t></w:r><w:bookmarkEnd w:id="'+$script:bookmarkCounter+'"/></w:p>'
   [void]$p.ParentNode.InsertAfter($doc.ImportNode($x.DocumentElement,$true),$p)
  }
  Upsert-Reference 'Candidate allocations were compared' 'Ref_Appendix_HoldoutExtra' ('The broader candidate-allocation trade-offs are shown in Appendix Figure A50 ('+(One 'A50')+').')
  Upsert-Reference 'The predictive advantage of 5 m over 10 m was not tested.' 'Ref_Appendix_BufferExtra' ('Class-level buffer-retention distributions and exact retained field counts are provided in Appendix Figures A46-A47 ('+(Span 'A46' 'A47')+').')
  Upsert-Reference 'Candidate geographic cross-validation designs were compared' 'Ref_Appendix_CVExtra' ('Fold-count comparisons, joint block-size/fold/gap comparisons and class-level gap diagnostics are presented in Appendix Figures A48-A49 ('+(Span 'A48' 'A49')+') and A51 ('+(One 'A51')+'), respectively.')
  Upsert-Reference 'Linear SVM direction-specific confusion matrices' 'Ref_Appendix_OtherCMs' ('The corresponding Random Forest and XGBoost temporal confusion matrices are provided in Appendix Figures A22-A27 ('+(Span 'A22' 'A27')+') and A28-A33 ('+(Span 'A28' 'A33')+'), respectively. Their spatio-temporal matrices are provided in Figures A34-A39 ('+(Span 'A34' 'A39')+') and A40-A45 ('+(Span 'A40' 'A45')+'), respectively. Together with main-report Figure 9 and Appendix Figures A8-A21, these cover all 39 full-class, field-level embeddings confusion matrices.')
  # Replace embedded figure bytes with the current figure files, preserving sizes and captions.
  for($n=1;$n -le 9;$n++){
   $cap=@($doc.SelectNodes('//w:body/w:p',$ns)|Where-Object {(Text-Of $_ $ns) -match ('^Figure '+$n+'\.')} )|Select-Object -First 1
   if(!$cap){throw "Main caption $n not found"};$prev=$cap.PreviousSibling;$blip=$null
   for($k=0;$k -lt 3 -and $prev;$k++){$blip=$prev.SelectSingleNode('.//a:blip',$ns);if($blip){break};$prev=$prev.PreviousSibling}
   if(!$blip){throw "Main figure $n drawing not found"}
   $rid=$blip.GetAttribute('embed',$rNS);$rel=@($rels.DocumentElement.ChildNodes|Where-Object Id -eq $rid)|Select-Object -First 1
   $name="media/mainCurrent$n.png";Copy-ImageEntry $z ('word/'+$name) (Join-Path $fig $mainSources[$n-1]);$rel.SetAttribute('Target',$name)
  }
  Add-PageFooter $z $doc $rels ''
  Write-Entry $z 'word/document.xml' $doc.OuterXml;Write-Entry $z 'word/_rels/document.xml.rels' $rels.OuterXml
 }finally{$z.Dispose()}
 $mdoc=$word.Documents.Open($mainStage,$false,$false,$false)
 $mdoc.Fields.Update()|Out-Null;$mdoc.Repaginate();$mainPages=[int]$mdoc.ComputeStatistics(2)
 $mdoc.Save();Write-Output 'Main report saved'
 $mdoc.Close(0);[void][Runtime.InteropServices.Marshal]::ReleaseComObject($mdoc);$mdoc=$null
 Write-Output "Preserved the edited main report; updated appendix references and current figure images ($mainPages pages)."
}finally{
 if($mdoc){$mdoc.Close(0)};if($adoc){$adoc.Close(0)}
 if($word){$word.Quit();[void][Runtime.InteropServices.Marshal]::ReleaseComObject($word)}
}
function Read-DocumentAudit($path){
 $zip=[IO.Compression.ZipArchive]::new([IO.File]::OpenRead($path),[IO.Compression.ZipArchiveMode]::Read)
 try{
  foreach($e in $zip.Entries|Where-Object {$_.FullName -match '\.(xml|rels)$'}){$r=[IO.StreamReader]::new($e.Open());try{[void]([xml]$r.ReadToEnd())}finally{$r.Dispose()}}
  $d=Read-XmlEntry $zip 'word/document.xml';$ns=Ns $d;$rel=Read-XmlEntry $zip 'word/_rels/document.xml.rels'
  $hashes=@();foreach($b in $d.SelectNodes('//a:blip',$ns)){
   $rid=$b.GetAttribute('embed',$rNS);$r=@($rel.DocumentElement.ChildNodes|Where-Object Id -eq $rid)|Select-Object -First 1
   $entry=$zip.GetEntry('word/'+$r.Target);if(!$entry){throw "Missing image $rid"}
   $s=$entry.Open();try{$hashes+=[BitConverter]::ToString([Security.Cryptography.SHA256]::Create().ComputeHash($s))}finally{$s.Dispose()}
  }
  return [pscustomobject]@{Text=@($d.SelectNodes('//w:body/w:p',$ns)|ForEach-Object {Text-Of $_ $ns});Hashes=$hashes}
 }finally{$zip.Dispose()}
}
$ma=Read-DocumentAudit (Join-Path $stage 'Embeddings_Report.docx')
$aa=Read-DocumentAudit $appendixStage
if($ma.Hashes.Count -ne 9 -or $aa.Hashes.Count -ne 53){throw 'Figure counts differ from the required main/appendix coverage'}
if(@($ma.Hashes|Where-Object {$_ -in $aa.Hashes}).Count){throw 'A main-report figure is repeated in the appendix'}
foreach($text in $originalText|Where-Object {$_ -and $_ -notmatch 'Appendix'}){if($text -notin $ma.Text){throw "Unexpected change to non-reference main text: $text"}}
$all=$ma.Text -join "`n"
foreach($i in 1..51){if($all -notmatch ('\bA'+$i+'\b')){
 # Compact ranges cover each intermediate figure explicitly through the registered range.
 $covered=$false;foreach($m in [regex]::Matches($all,'A(\d+)-A(\d+)')){if($i -ge [int]$m.Groups[1].Value -and $i -le [int]$m.Groups[2].Value){$covered=$true}}
 if(!$covered){throw "Appendix figure A$i is not cited in the main report"}
}}
if($all -notmatch 'A3\(a\)-A3\(b\)' -or $all -notmatch 'A7\(a\)-A7\(b\)'){throw 'Subpanels are not cited'}
# Only replace the same published filenames after all validations have passed.
foreach($p in @($mainPath,$appendixPath)){$s=[IO.File]::Open($p,'Open','ReadWrite','None');$s.Dispose()}
foreach($name in @('Embeddings_Report.docx','Embeddings_Appendix.docx')){Copy-Item -LiteralPath (Join-Path $stage $name) -Destination (Join-Path $reports $name) -Force}
Copy-Item -LiteralPath (Join-Path $stage 'Appendix_Figure_Index.csv') -Destination (Join-Path $reports 'tables/Appendix_Figure_Index.csv') -Force
$locations=[Collections.Generic.List[string]]::new()
for($n=1;$n -le 9;$n++){$cap=@($ma.Text|Where-Object {$_ -match ('^Figure '+$n+'\.')} )[0];$locations.Add($cap+"`t"+'reports/figures/'+$mainSources[$n-1])}
foreach($j in $jobs){$locations.Add($j.caption+' [Appendix p. '+$j.page+']'+"`t"+'reports/figures/'+$j.png)}
[IO.File]::WriteAllLines((Join-Path $reports 'Figure_Locations.txt'),$locations,[Text.UTF8Encoding]::new($false))
$audit=@(
 'Complete appendix coverage and pagination audit',
 'Main report: 9 figures, including 1 spatial SVM confusion matrix.',
 'Appendix: 53 panels, including 38 full-class field-level embeddings confusion matrices.',
 'All 39 embeddings field confusion matrices are included across the two documents.',
 'No main-report figure image is repeated in the appendix (embedded-image hashes checked).',
 'All 51 appendix figure numbers and their A3/A7 subpanels are referenced from the main text.',
 "Appendix: $appendixPages pages; main report: $mainPages pages. Page references verified using Microsoft Word.",
 'Non-reference main-report paragraphs were preserved; current figure images were refreshed.',
 'No model fitting, test assessment or source-data changes were performed.',
 ('Backup: '+$backup),
 'Page references were verified in Microsoft Word. If the appendix is edited, rerun this updater to refresh them.'
)
[IO.File]::WriteAllLines((Join-Path $reports 'Appendix_Coverage_Check.txt'),$audit,[Text.UTF8Encoding]::new($false))
Write-Output ('Updated the same report and appendix filenames. '+$appendixPages+' appendix pages; all figures referenced with verified page numbers.')
