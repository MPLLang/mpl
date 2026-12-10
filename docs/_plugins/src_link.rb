# {% src FILE "TEXT" %} links to the one line of FILE holding TEXT, at the
# commit being built; {% src FILE "TEXT" "END" %} links from there to the
# next line holding END. Anything else fails the build. See docs/README.md.

module MPLDocs
  module SrcLink
    QUOTED = /"([^"]*)"|'([^']*)'/

    @files = {}
    @repo = nil

    class << self
      def reset
        @files = {}
        @repo = nil
      end

      def repo(site)
        @repo ||= begin
          root = git(site.source, "rev-parse", "--show-toplevel")
          { root: root,
            commit: git(root, "rev-parse", "HEAD"),
            name: ENV.fetch("GITHUB_REPOSITORY", "MPLLang/mpl") }
        end
      end

      def lines(repo, path)
        @files[path] ||= begin
          file = File.join(repo[:root], path)
          raise ArgumentError, "src: no file #{path}" unless File.file?(file)
          git(repo[:root], "ls-files", "--error-unmatch", "--", path, what: "src: #{path} is not tracked by git")
          unless git(repo[:root], "status", "--porcelain", "--", path).empty?
            Jekyll.logger.warn "src:", "#{path} has uncommitted changes; its links use HEAD's commit"
          end
          File.readlines(file, chomp: true)
        end
      end

      def git(dir, *args, what: nil)
        out = IO.popen(["git", "-C", dir, *args], err: File::NULL, &:read).strip
        unless $?.success?
          raise ArgumentError, what || "src: needs a git checkout (git #{args.join(' ')} failed in #{dir})"
        end
        out
      end
    end

    class Tag < Liquid::Tag
      def initialize(tag_name, markup, parse_context)
        super
        @path, rest = markup.strip.split(/\s+/, 2)
        rest = rest.to_s
        @texts = rest.scan(QUOTED).map { |d, s| d || s }
        unless @path && [1, 2].include?(@texts.length) && rest.gsub(QUOTED, "").strip.empty?
          raise ArgumentError, "src: expected FILE \"TEXT\" [\"END\"], got: #{markup.strip}"
        end
        if @path.start_with?("/") || @path.split("/").any? { |c| c.empty? || c == "." || c == ".." }
          raise ArgumentError, "src: #{@path}: give a plain path inside the repository"
        end
        raise ArgumentError, "src: empty text in: #{markup.strip}" if @texts.any?(&:empty?)
      end

      def render(context)
        repo = SrcLink.repo(context.registers[:site])
        lines = SrcLink.lines(repo, @path)
        first, last = @texts
        hits = lines.each_index.select { |i| lines[i].include?(first) }
        unless hits.length == 1
          where = hits.empty? ? "on no line" : "on lines #{hits.map { |i| i + 1 }.join(', ')}"
          raise ArgumentError, "src: #{@path}: #{first.inspect} is #{where}"
        end
        from = hits[0]
        to = from
        if last
          to = (from...lines.length).find { |i| lines[i].include?(last) }
          raise ArgumentError, "src: #{@path}: #{last.inspect} is on no line from line #{from + 1} on" unless to
        end
        anchor = to == from ? "#L#{from + 1}" : "#L#{from + 1}-L#{to + 1}"
        "https://github.com/#{repo[:name]}/blob/#{repo[:commit]}/#{@path}#{anchor}"
      end
    end
  end
end

Jekyll::Hooks.register(:site, :after_reset) { MPLDocs::SrcLink.reset }
Liquid::Template.register_tag("src", MPLDocs::SrcLink::Tag)
