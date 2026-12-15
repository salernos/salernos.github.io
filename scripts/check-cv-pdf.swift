// Native macOS PDF inspection, reused by scripts/test-cv.R.
import Foundation
import AppKit
import PDFKit
import CoreGraphics
let input=URL(fileURLWithPath:CommandLine.arguments[1])
guard let pdf=PDFDocument(url:input),let cg=CGPDFDocument(input as CFURL) else {fatalError("Cannot read rendered CV")}
var all="",fonts=Set<String>(),links=[String](),embedded=[String:Bool](),pageSizes=[[String:Double]](),pageNumberChecks=[Bool](),reviewNoticePages=[Bool]()
var pageTexts=[String](),remoteActions=[String]()
func fontInfo(_ font:CGPDFDictionaryRef)->(String,Bool) {
 var name:UnsafePointer<CChar>?;CGPDFDictionaryGetName(font,"BaseFont",&name)
 let label=name.map{String(cString:$0)} ?? "unnamed"
 var descriptor:CGPDFDictionaryRef?
 if !CGPDFDictionaryGetDictionary(font,"FontDescriptor",&descriptor) {
  var descendants:CGPDFArrayRef?;var child:CGPDFDictionaryRef?
  if CGPDFDictionaryGetArray(font,"DescendantFonts",&descendants),let d=descendants,CGPDFArrayGetDictionary(d,0,&child),let child=child {
   CGPDFDictionaryGetDictionary(child,"FontDescriptor",&descriptor)
  }
 }
 guard let desc=descriptor else{return (label,false)}
 return(label,["FontFile","FontFile2","FontFile3"].contains{key in var stream:CGPDFStreamRef?;return CGPDFDictionaryGetStream(desc,key,&stream)})
}
for i in 0..<pdf.pageCount {
 guard let page=pdf.page(at:i) else{continue}
 let pageText=page.string ?? ""
 pageTexts.append(pageText.precomposedStringWithCompatibilityMapping)
 all += pageText+"\n"
 let bounds=page.bounds(for:.mediaBox)
 pageSizes.append(["width":bounds.width,"height":bounds.height])
 let footerNumber=page.selection(for:NSRect(x:bounds.midX,y:bounds.minY,width:bounds.width/2,height:50))?.string?.trimmingCharacters(in:.whitespacesAndNewlines)
 pageNumberChecks.append(footerNumber?.hasSuffix(String(i+1)) == true)
 let normalizedNotice=pageText.replacingOccurrences(of:"\\s*-\\s*",with:" - ",options:.regularExpression)
 reviewNoticePages.append(normalizedNotice.contains("Review copy - Not for distribution"))
 links += page.annotations.compactMap{$0.url?.absoluteString}
 remoteActions += page.annotations.compactMap { $0.action as? PDFActionRemoteGoTo }.map { String(describing:$0) }
 if let text=page.attributedString {
  text.enumerateAttribute(.font,in:NSRange(location:0,length:text.length)){v,_,_ in
   if let f=v as? NSFont{fonts.insert("\(f.fontName) \(String(format:"%.1f",f.pointSize))")}
  }
 }
 if let page=cg.page(at:i+1),let pageDict=page.dictionary {
  var resources:CGPDFDictionaryRef?;CGPDFDictionaryGetDictionary(pageDict,"Resources",&resources)
  var dict:CGPDFDictionaryRef?
  if let r=resources,CGPDFDictionaryGetDictionary(r,"Font",&dict),let dict=dict {
   let values=NSMutableDictionary()
   CGPDFDictionaryApplyFunction(dict,{_,object,info in
    var font:CGPDFDictionaryRef?
    if CGPDFObjectGetValue(object,.dictionary,&font),let f=font {
     let (name,isEmbedded)=fontInfo(f)
     let box=Unmanaged<NSMutableDictionary>.fromOpaque(info!).takeUnretainedValue()
     box[name]=isEmbedded
    }
   },Unmanaged.passUnretained(values).toOpaque())
   for(k,v)in values{embedded[k as! String]=v as? Bool ?? false}
  }
 }
}
func outlines(_ node:PDFOutline?,_ depth:Int=0)->[[String:Any]] {
 guard let node=node else{return []}
 var result=[[String:Any]]()
 for i in 0..<node.numberOfChildren {
  if let child=node.child(at:i) {
   result.append(["title":child.label ?? "","level":depth,"page":child.destination?.page.map{pdf.index(for:$0)+1} ?? 0])
   result += outlines(child,depth+1)
  }
 }
 return result
}
let bookmarks=outlines(pdf.outlineRoot)
var dashCounts=[String:Int]()
for cp:UInt32 in [0x002D,0x00AD,0x2010,0x2011,0x2012,0x2013,0x2014,0x2015,0x2212,0xFE58,0xFE63,0xFF0D] {
 dashCounts[String(format:"U+%04X",cp)]=all.unicodeScalars.filter{$0.value==cp}.count
}
let checks:[String:Any]=[
 "text":all.precomposedStringWithCompatibilityMapping,
 "page_texts":pageTexts,
 "pages":pdf.pageCount,"page_sizes":pageSizes,"page_number_checks":pageNumberChecks,"review_notice_pages":reviewNoticePages,"private_use_characters":all.unicodeScalars.filter{(0xE000...0xF8FF).contains($0.value)}.count,"searchable_characters":all.count,"ascii_hyphens":dashCounts["U+002D"]!,"nonbreaking_hyphens":dashCounts["U+2011"]!,"dash_characters":dashCounts,"bookmarks":bookmarks,"bookmark_count":bookmarks.count,"en_dashes":all.filter{$0=="\u{2013}"}.count,
 "em_dashes":all.filter{$0=="\u{2014}"}.count,
 "double_hyphens":all.components(separatedBy:"--").count-1,
 "fonts":fonts.sorted(),"embedded_fonts":embedded,
 "link_annotations":links.count,"link_destinations":links,"remote_actions":remoteActions,
 "invalid_links":links.filter{value in
  let schemeOK=value.hasPrefix("https://") || value.hasPrefix("http://") || value.hasPrefix("mailto:")
  let host=URLComponents(string:value)?.host?.lowercased() ?? ""
  return !schemeOK || ["localhost","127.0.0.1","::1"].contains(host)
 }
]
let data=try JSONSerialization.data(withJSONObject:checks,options:[.prettyPrinted,.sortedKeys])
print(String(data:data,encoding:.utf8)!)
